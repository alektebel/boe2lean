"""OCR engines + eval against the BOE XML as ground truth.

Why this works as a benchmark: the BOE publishes the same consolidated text as a
PDF and as structured XML. We OCR rendered PDF pages and score them against the
XML, so every page has an exact, independent reference. Real targets later are
scanned historical gazettes, where no XML exists; this eval tells us which engine
to trust there.

Engines
- textlayer   : the PDF's embedded text. Not OCR: a sanity baseline that should
                score ~0 CER; if it doesn't, the alignment is broken, not the OCR.
- tesseract   : classical baseline (needs `tesseract-data-spa`).
- vlm:<provider>:<model> : vision-language model, e.g. vlm:hf:Qwen/Qwen3-VL-8B-Instruct.

Metrics (char/word-weighted over normative paragraphs): CER, WER, number fidelity (digit tokens like "48.4", "2/2015";
an OCR error there changes the law), citation recall.
"""

import json
import re
import shutil
import statistics as st
import subprocess
import tempfile
from datetime import datetime
from pathlib import Path

import pymupdf
from defusedxml import ElementTree as ET
from rapidfuzz import fuzz
from rapidfuzz.distance import Levenshtein

from . import llm, tracing
from .evals import REFERENCE
from .paths import CACHE

OCR_PROMPT = (
    "Transcribe exactamente el texto de esta página del Boletín Oficial del Estado. "
    "Conserva ortografía, tildes, mayúsculas, numeración y signos. "
    "Una línea de salida por párrafo. No añadas comentarios ni formato Markdown."
)
HEADER = re.compile(
    r"^(BOLET[IÍ]N OFICIAL DEL ESTADO|LEGISLACI[OÓ]N CONSOLIDADA|P[áa]gina \d+(?: de \d+)?|"
    r"Texto consolidado|[ÚU]ltima modificaci[oó]n:.*|cve: .*|Verificable en .*)$",
    re.I | re.M,
)
DIGITS = re.compile(r"\d+(?:[.,/º]\d+)*")


def clean(text: str) -> str:
    text = HEADER.sub("", text)
    text = re.sub(r"(\w)-\n(\w)", r"\1\2", text)  # de-hyphenate line breaks
    return re.sub(r"\s+", " ", text).strip()


def truth_paragraphs(xml_path: Path, min_chars: int = 40) -> list[str]:
    """Normative paragraphs of the latest version of every block. Amendment notes
    (<blockquote>) are excluded: the PDF lays them out differently and they are
    not law, so they would measure layout, not reading accuracy."""
    root = ET.parse(xml_path).getroot()
    out = []
    for b in root.iter("bloque"):
        vs = b.findall("version")
        if not vs:
            continue
        for el in vs[-1]:
            if el.tag == "blockquote":
                continue
            t = clean("".join(el.itertext()))
            if len(t) >= min_chars:
                out.append(t)
    return out


def key(s: str) -> str:
    """Aggressive normalization used only to *locate* paragraphs, never to score."""
    return re.sub(r"\W+", " ", s.lower()).strip()


def render(pdf: Path, page: int, dpi: int = 200) -> bytes:
    with pymupdf.open(pdf) as doc:
        return doc[page].get_pixmap(dpi=dpi).tobytes("png")


def n_pages(pdf: Path) -> int:
    with pymupdf.open(pdf) as doc:
        return doc.page_count


# ---------------------------------------------------------------- engines


def ocr_page(engine: str, pdf: Path, page: int) -> str:
    cache = CACHE / "ocr" / engine.replace("/", "_").replace(":", "_") / f"{pdf.stem}-p{page:04d}.txt"
    if cache.exists():
        return cache.read_text()
    if engine == "textlayer":
        with pymupdf.open(pdf) as doc:
            text = doc[page].get_text()
    elif engine == "tesseract":
        if not shutil.which("tesseract"):
            raise RuntimeError("tesseract not installed")
        langs = subprocess.run(["tesseract", "--list-langs"], capture_output=True, text=True).stdout.split()
        if "spa" not in langs:
            raise RuntimeError("Spanish data missing: sudo pacman -S tesseract-data-spa")
        with tempfile.TemporaryDirectory() as d:
            img = Path(d) / "p.png"
            img.write_bytes(render(pdf, page, dpi=300))
            text = subprocess.run(
                ["tesseract", str(img), "-", "-l", "spa"], capture_output=True, text=True, check=True
            ).stdout
    elif engine.startswith("vlm:"):
        text = llm.chat(engine[4:], llm.image_message(OCR_PROMPT, render(pdf, page)), think=False, max_tokens=8192,
                        gen_name="ocr")
    else:
        raise ValueError(engine)
    cache.parent.mkdir(parents=True, exist_ok=True)
    cache.write_text(text)
    return text


# ---------------------------------------------------------------- alignment + metrics


def page_map(pdf: Path, pages: list[int], paragraphs: list[str]) -> dict[int, list[int]]:
    """Which truth paragraphs lie entirely on each page, located via the born-digital
    text layer. Paragraphs split across pages are left out for every engine alike."""
    keys = [key(p) for p in paragraphs]
    out = {}
    for pg in pages:
        k = key(clean(ocr_page("textlayer", pdf, pg)))
        out[pg] = [i for i, pk in enumerate(keys) if pk in k]
    return out


def para_metrics(ref: str, hyp_page: str) -> dict:
    """Score one truth paragraph against the best-matching span of an engine's page.
    Not found (score < 50) means fully missed: distance = len(ref)."""
    al = fuzz.partial_ratio_alignment(ref, hyp_page)
    found = al is not None and al.score >= 50
    hyp = hyp_page[al.dest_start : al.dest_end] if found else ""
    rw, hw = ref.split(), hyp.split()
    rd, hd = DIGITS.findall(ref), DIGITS.findall(hyp)
    rc = [m.group(0).lower() for m in REFERENCE.finditer(ref)]
    return {
        "chars": len(ref),
        "char_dist": Levenshtein.distance(hyp, ref),
        "words": len(rw),
        "word_dist": Levenshtein.distance(hw, rw),
        "nums": len(rd),
        "nums_hit": sum(min(hd.count(x), rd.count(x)) for x in set(rd)),
        "nums_pred": len(hd),
        "cites": len(rc),
        "cites_hit": sum(c in hyp.lower() for c in rc),
        "missed": not found,
    }


def evaluate(engines: list[str], pdf: Path, xml: Path, pages: list[int]) -> dict:
    paragraphs = truth_paragraphs(xml)
    pmap = page_map(pdf, pages, paragraphs)
    report = {"_scored_paragraphs": sum(map(len, pmap.values())), "_pages": pages}
    sid = f"ocr-{datetime.now():%Y%m%d-%H%M%S}"
    for eng in engines:
        tot, errors, per_page = {}, [], []
        with tracing.session(sid, tags=["ocr", eng], metadata={"engine": eng, "pdf": pdf.name}):
            for pg in pages:
                if not pmap[pg]:
                    continue
                with tracing.observation(f"ocr p{pg + 1} {eng}", as_type="chain",
                                         input={"engine": eng, "page": pg + 1, "paragraphs": len(pmap[pg])}) as root:
                    try:
                        hyp = clean(ocr_page(eng, pdf, pg))
                    except Exception as e:  # engine unavailable / API failure: record, don't hide
                        root.update(level="ERROR", status_message=str(e)[:500])
                        errors.append({"page": pg, "error": str(e)[:300]})
                        if isinstance(e, RuntimeError):
                            break
                        continue
                    page_tot, missed = {}, []
                    for i in pmap[pg]:
                        m = para_metrics(paragraphs[i], hyp)
                        if m["missed"]:
                            missed.append(paragraphs[i][:120])
                        for k, v in m.items():
                            tot[k] = tot.get(k, 0) + v
                            page_tot[k] = page_tot.get(k, 0) + v
                    cer = page_tot["char_dist"] / page_tot["chars"]
                    per_page.append({"page": pg, "cer": round(cer, 4)})
                    root.update(output={"text": hyp, "missed_paragraphs": missed})
                    tid = tracing.current_trace_id()
                    tracing.score(tid, "cer", round(cer, 4))
                    tracing.score(tid, "wer", round(page_tot["word_dist"] / max(1, page_tot["words"]), 4))
                    if page_tot["nums"]:
                        tracing.score(tid, "num_recall", round(page_tot["nums_hit"] / page_tot["nums"], 4))
                    tracing.score(tid, "missed_paragraphs", len(missed))
        tracing.flush()

        def r(a, b):
            return round(tot[a] / tot[b], 4) if tot.get(b) else None

        report[eng] = {
            "pages_scored": len(per_page),
            "errors": errors[:5],
            "cer": r("char_dist", "chars"),
            "wer": r("word_dist", "words"),
            "num_recall": r("nums_hit", "nums"),
            "num_precision": r("nums_hit", "nums_pred"),
            "citation_recall": r("cites_hit", "cites"),
            "missed_paragraphs": tot.get("missed", 0),
            "worst_pages": sorted(per_page, key=lambda x: -x["cer"])[:5],
        }
    return report


def to_markdown(report: dict) -> str:
    rows = ["| engine | pages | CER | WER | number recall | number precision | citation recall |", "|---|---|---|---|---|---|---|"]
    for e, r in report.items():
        if e.startswith("_"):
            continue
        rows.append(
            f"| {e} | {r['pages_scored']} | {r['cer']} | {r['wer']} | {r['num_recall']} | "
            f"{r['num_precision']} | {r['citation_recall']} |"
        )
    return "\n".join(rows) + "\n"


def save(report: dict, out: Path) -> None:
    out.write_text(json.dumps(report, ensure_ascii=False, indent=2))
