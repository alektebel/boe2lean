"""boe2lean command line.

  boe2lean models                         list models of a provider (hf | ollama | nan)
  boe2lean fetch [--pdf]                  download the ET consolidated XML (and PDF)
  boe2lean segment [--as-of YYYYMMDD]     XML -> data/processed/et_apartados.jsonl
  boe2lean extract --model M [--k 3 --temperature 0.7] [--ids a14.1,a59.4 | --gold-only | --limit N]
  boe2lean extract ... --prompt v2        v2 (default): model = structure only, rules.py = plazos/cuantías/referencias
  boe2lean eval [--runs data/processed/extractions.jsonl]
  boe2lean ocr-eval --engines textlayer,tesseract,vlm:MODEL [--pages 5-15 | --sample 20]
"""

import argparse
import json
import random
from datetime import datetime

from pathlib import Path

from . import boe, evals, extract, llm, ocr, segment, tracing
from .paths import GOLD, PROCESSED, REPORTS

APARTADOS = PROCESSED / "et_apartados.jsonl"
EXTRACTIONS = PROCESSED / "extractions.jsonl"


def _pages(spec: str | None, sample: int | None, total: int, seed: int) -> list[int]:
    if spec:
        a, _, b = spec.partition("-")
        return list(range(int(a) - 1, int(b or a)))
    rng = random.Random(seed)
    return sorted(rng.sample(range(total), min(sample or 20, total)))


def main() -> None:
    ap = argparse.ArgumentParser(prog="boe2lean")
    sub = ap.add_subparsers(dest="cmd", required=True)
    mo = sub.add_parser("models")
    mo.add_argument("--provider", default="hf")
    f = sub.add_parser("fetch")
    f.add_argument("--pdf", action="store_true")
    s = sub.add_parser("segment")
    s.add_argument("--as-of")
    e = sub.add_parser("extract")
    e.add_argument("--model", default=llm.MODELS["extract"])
    e.add_argument("--k", type=int, default=1)
    e.add_argument("--temperature", type=float, default=0.0)
    e.add_argument("--ids")
    e.add_argument("--gold-only", action="store_true")
    e.add_argument("--limit", type=int)
    e.add_argument("--workers", type=int, default=1, help="parallel calls (remote APIs; keep 1 for Ollama)")
    e.add_argument("--prompt", choices=sorted(extract.PROMPTS), default=extract.PROMPT_VERSION)
    e.add_argument("--think", choices=["on", "off"], help="reasoning on/off for hybrid models; default = model default")
    fz = sub.add_parser("formalize", help="article -> Lean with compile/repair loop")
    fz.add_argument("--model", default="qdiv:unlimited:qwen/qwen3.6-35b")
    fz.add_argument("--articles", help="comma-separated bloques, e.g. a37,a38; default all")
    fz.add_argument("--tag")
    fz.add_argument("--workers", type=int, default=2)
    fz.add_argument("--retry-failed", action="store_true", help="only articles whose last row failed (needs --tag)")
    an = sub.add_parser("anomalies", help="search formalized articles for conflicts, dilemmas, dead rules")
    an.add_argument("--tag", default="et-qwen36")
    an.add_argument("--workers", type=int, default=4)
    v = sub.add_parser("eval")
    v.add_argument("--runs", default=str(EXTRACTIONS))
    o = sub.add_parser("ocr-eval")
    o.add_argument("--engines", default="textlayer,tesseract")
    o.add_argument("--pages")
    o.add_argument("--sample", type=int)
    o.add_argument("--seed", type=int, default=0)
    a = ap.parse_args()

    stamp = datetime.now().strftime("%Y%m%d-%H%M%S")
    if a.cmd == "models":
        print("\n".join(llm.list_models(a.provider)))
    elif a.cmd == "fetch":
        print(boe.fetch_xml(force=True))
        if a.pdf:
            print(boe.fetch_pdf(force=True))
    elif a.cmd == "segment":
        aps = segment.segment(boe.fetch_xml(), a.as_of)
        segment.write_jsonl(aps, APARTADOS)
        print(f"{len(aps)} apartados -> {APARTADOS}")
    elif a.cmd == "extract":
        aps = segment.read_jsonl(APARTADOS)
        if a.ids:
            want = set(a.ids.split(","))
            aps = [x for x in aps if x.id in want]
        elif a.gold_only:
            g = evals.load_gold(GOLD)
            aps = [x for x in aps if x.id in g]
        if a.limit:
            aps = aps[: a.limit]
        if a.k > 1 and a.temperature == 0:
            ap.error("--k > 1 needs --temperature > 0, otherwise samples are identical")
        think = None if a.think is None else a.think == "on"
        extract.run(aps, a.model, a.k, EXTRACTIONS, a.temperature, think, gold=evals.load_gold(GOLD), prompt=a.prompt, workers=a.workers)
    elif a.cmd == "formalize":
        from . import formalize
        arts = formalize.failed(a.tag) if a.retry_failed else (a.articles.split(",") if a.articles else None)
        rows = formalize.run(arts, a.model, a.tag, a.workers)
        print(f"{sum(r.ok for r in rows)}/{len(rows)} articles compile")
    elif a.cmd == "anomalies":
        from collections import Counter

        from . import conflicts
        rs = conflicts.run(a.tag, a.workers)
        print(dict(Counter(r["kind"] for r in rs)))
        for r in rs:
            if r["kind"] != "REPARADORA":
                print(r["kind"], r["article"], r.get("ids"), r.get("detail", ""))
    elif a.cmd == "eval":
        aps = {x.id: x for x in segment.read_jsonl(APARTADOS)}
        results, gold = extract.load(Path(a.runs)), evals.load_gold(GOLD)
        rep = evals.evaluate(results, aps, gold)
        rep["_rules_baseline"] = evals.rules_report(aps, gold)
        if tracing.enabled():  # refresh per-trace scores with the current metric code
            for r in results:
                if r.trace_id:
                    ex = evals.Extraccion.model_validate(r.extraccion) if r.ok else None
                    evals.trace_scores(r.trace_id, ex, aps[r.apartado_id].texto, gold.get(r.apartado_id), r.repairs, r.error)
            tracing.flush()
        (REPORTS / f"extraction-{stamp}.json").write_text(json.dumps(rep, ensure_ascii=False, indent=2))
        md = evals.to_markdown(rep)
        (REPORTS / f"extraction-{stamp}.md").write_text(md)
        print(md)
        print("rules-only baseline (surface atoms):", json.dumps(rep["_rules_baseline"]))
    elif a.cmd == "ocr-eval":
        pdf, xml = boe.fetch_pdf(), boe.fetch_xml()
        pages = _pages(a.pages, a.sample, ocr.n_pages(pdf), a.seed)
        rep = ocr.evaluate(a.engines.split(","), pdf, xml, pages)
        ocr.save(rep, REPORTS / f"ocr-{stamp}.json")
        md = ocr.to_markdown(rep)
        (REPORTS / f"ocr-{stamp}.md").write_text(md)
        print(md)
        print(f"{rep['_scored_paragraphs']} normative paragraphs scored on {len(pages)} pages")
        for eng, r in rep.items():
            if not eng.startswith("_") and r["errors"]:
                print(eng, "errors:", r["errors"][0])


if __name__ == "__main__":
    main()
