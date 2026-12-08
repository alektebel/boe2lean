"""Extraction evals.

Three tiers, cheapest first (see docs/EVALS.md for the rationale):

A. Reference-free, on every output
   - validity:   parses and validates against the schema (and how many repairs it took)
   - grounding:  every span is a verbatim substring of the source (hallucination rate)
   - values:     numeric `valor` agrees with the number written in the span ("seis meses" -> 6)
   - cue recall: textual cues the source *forces* (durations, article/law citations,
                 "salvo/excepto" exception markers, modal verbs) are covered by the right atom type
B. Against gold (data/gold/*.jsonl): span-level P/R/F1 per atom type, modalidad accuracy,
   exception-link accuracy, norm-count error
C. Stability: pairwise agreement between samples of one model (self-consistency) and
   between models (cross-model). Low agreement flags ambiguous apartados (RQ2 signal).
"""

import itertools
import json
import re
import statistics as st
from collections import defaultdict
from pathlib import Path

from rapidfuzz import fuzz

from . import tracing
from .schema import ATOM_FIELDS, Extraccion, atoms
from .segment import Apartado

# ---------------------------------------------------------------- helpers

_WS = re.compile(r"\s+")
_TOK = re.compile(r"\w+", re.U)


def norm(s: str) -> str:
    return _WS.sub(" ", s.replace("«", '"').replace("»", '"')).strip()


def tokens(s: str) -> list[str]:
    return _TOK.findall(s.lower())


def token_f1(a: str, b: str) -> float:
    ta, tb = tokens(a), tokens(b)
    if not ta or not tb:
        return 0.0
    common = sum(min(ta.count(t), tb.count(t)) for t in set(ta))
    if not common:
        return 0.0
    p, r = common / len(ta), common / len(tb)
    return 2 * p * r / (p + r)


NUMS = {
    "un": 1, "uno": 1, "una": 1, "dos": 2, "tres": 3, "cuatro": 4, "cinco": 5, "seis": 6, "siete": 7,
    "ocho": 8, "nueve": 9, "diez": 10, "once": 11, "doce": 12, "trece": 13, "catorce": 14, "quince": 15,
    "dieciséis": 16, "diecisiete": 17, "dieciocho": 18, "diecinueve": 19, "veinte": 20, "veintiuno": 21,
    "veintidós": 22, "veinticinco": 25, "treinta": 30, "cuarenta": 40, "cuarenta y cinco": 45,
    "cincuenta": 50, "sesenta": 60, "setenta": 70, "ochenta": 80, "noventa": 90, "cien": 100, "ciento": 100,
    "doscientos": 200, "trescientos": 300, "mil": 1000, "medio": 0.5, "media": 0.5,
}
_NUMWORD = "|".join(sorted(map(re.escape, NUMS), key=len, reverse=True))
_NUMBER = re.compile(rf"\b(\d+(?:[.,]\d+)?|{_NUMWORD})\b", re.I)
_UNIT = r"(?:días?|meses|mes|años?|semanas?|horas?|minutos?)"
DURATION = re.compile(rf"\b(?:\d+(?:[.,]\d+)?|{_NUMWORD})\s+(?:\w+\s+)?{_UNIT}\b", re.I)
REFERENCE = re.compile(
    r"\b(?:artículos?\s+\d+(?:\.\d+)?|apartados?\s+\d+|(?:Ley|Real Decreto(?:-ley| Legislativo)?|"
    r"Ley Orgánica)\s+\d+/\d{4}|convenios?\s+colectivos?)",
    re.I,
)
EXCEPTION = re.compile(r"\b(salvo|excepto|a excepción de|no obstante|sin perjuicio de)\b", re.I)
MODAL = re.compile(
    r"\b(deberán?|podrán?|tendrán? derecho|estará?n? obligad[oa]s?|será?n? nul[oa]s?|"
    r"queda(?:rá)?n? prohibid[oa]s?|prescribirán?|caducará|se considerará?n?|se entenderá?n?)\b",
    re.I,
)


def numbers_in(s: str) -> list[float]:
    out = []
    for m in _NUMBER.finditer(s):
        t = m.group(1).lower()
        out.append(float(t.replace(",", ".")) if t[0].isdigit() else float(NUMS[t]))
    return out


def _overlaps(span: str, target: str, threshold: float = 0.5) -> bool:
    """Does an extracted span cover a cue? (cue tokens mostly inside the span)"""
    ts, tt = set(tokens(span)), tokens(target)
    return bool(tt) and sum(t in ts for t in tt) / len(tt) >= threshold


# ---------------------------------------------------------------- tier A


_GAP = re.compile(r"\s*(?:\.\.\.|…|\[…\]|\[\.\.\.\])\s*")


def classify_span(text: str, src: str) -> str:
    """exact | near | discontinuous | reconstructed | invented   (src already norm()-ed)

    discontinuous: verbatim fragments joined by "..." (forbidden by the guidelines, but no new content)
    reconstructed: every word occurs in the source, not contiguously: ellipsis resolution or reordering
    invented:      contains words absent from the source: true hallucination
    """
    t = norm(text)
    if t and t in src:
        return "exact"
    if t and fuzz.partial_ratio(t, src) >= 95:
        return "near"
    frags = [f for f in _GAP.split(t) if f]
    if len(frags) > 1:
        pos = 0
        for f in frags:
            pos = src.find(f, pos)
            if pos < 0:
                break
            pos += len(f)
        else:
            return "discontinuous"
    src_tokens = set(tokens(src))
    if tokens(t) and all(w in src_tokens for w in tokens(t)):
        return "reconstructed"
    return "invented"


def grounding(ex: Extraccion, source: str) -> dict:
    """`ungrounded` = any non-verbatim span (guideline violation); `invented` = new words (hallucination)."""
    src = norm(source)
    counts = {k: 0 for k in ("exact", "near", "discontinuous", "reconstructed", "invented")}
    examples = []
    for _, kind, text in atoms(ex):
        c = classify_span(text, src)
        counts[c] += 1
        if c not in ("exact", "near"):
            examples.append((c, kind, text))
    n = sum(counts.values())
    ungrounded = counts["discontinuous"] + counts["reconstructed"] + counts["invented"]
    return {"spans": n, **counts, "ungrounded": ungrounded, "ungrounded_examples": examples[:5]}


def coverage(ex: Extraccion, source: str, kinds=("destinatario", "condicion", "consecuencia")) -> set[int]:
    """Character positions of the normalized source covered by the given span types.
    Boundary-insensitive: moving words between condición and consecuencia doesn't change it."""
    src = norm(source)
    covered: set[int] = set()
    for _, kind, text in atoms(ex):
        if kind not in kinds:
            continue
        for f in _GAP.split(norm(text)):
            pos = src.find(f) if f else -1
            if pos >= 0:
                covered.update(i for i in range(pos, pos + len(f)) if not src[i].isspace())
    return covered


def values(ex: Extraccion) -> dict:
    ok = wrong = missing = 0
    for n in ex.normas:
        for q in [*n.plazos, *n.cuantias]:
            written = numbers_in(q.texto)
            if q.valor is None:
                missing += bool(written)
            elif not written or q.valor in written:
                ok += 1  # no number in span (e.g. "en esta misma proporción") or match
            else:
                wrong += 1
    return {"value_ok": ok, "value_wrong": wrong, "value_missing": missing}


def cue_recall(ex: Extraccion, source: str) -> dict:
    by_kind = defaultdict(list)
    for _, kind, text in atoms(ex):
        by_kind[kind].append(text)
    numeric = by_kind["plazo"] + by_kind["cuantia"]
    durs = [m.group(0) for m in DURATION.finditer(source)]
    refs = [m.group(0) for m in REFERENCE.finditer(source)]
    exc = len(EXCEPTION.findall(source))
    return {
        "dur_cues": len(durs),
        "dur_hit": sum(any(_overlaps(s, d) for s in numeric) for d in durs),
        "ref_cues": len(refs),
        "ref_hit": sum(any(_overlaps(s, r) for s in by_kind["referencia"] + by_kind["termino_abierto"]) for r in refs),
        "exc_cues": exc,
        "exc_links": sum(n.excepcion_de is not None for n in ex.normas),
        "modal_cues": len(MODAL.findall(source)),
        "normas": len(ex.normas),
    }


# ---------------------------------------------------------------- tier B


def _match(pred: list[str], gold: list[str], thr: float = 0.5) -> list[tuple[int, int]]:
    """Greedy one-to-one matching by token F1, best pairs first."""
    pairs = sorted(
        ((token_f1(p, g), i, j) for i, p in enumerate(pred) for j, g in enumerate(gold)), reverse=True
    )
    used_p, used_g, out = set(), set(), []
    for score, i, j in pairs:
        if score < thr:
            break
        if i not in used_p and j not in used_g:
            used_p.add(i), used_g.add(j), out.append((i, j))
    return out


def compare(pred: Extraccion, gold: Extraccion, source: str | None = None) -> dict:
    """Span P/R/F1 counts per atom type + norm-level modalidad/exception accuracy."""
    res = {}
    pa, ga = atoms(pred), atoms(gold)
    for kind in ATOM_FIELDS:
        p = [t for _, k, t in pa if k == kind]
        g = [t for _, k, t in ga if k == kind]
        tp = len(_match(p, g))
        res[kind] = {"tp": tp, "fp": len(p) - tp, "fn": len(g) - tp}

    # align normas by all their core text, so a condición/consecuencia boundary shift doesn't break alignment
    def core(n):
        return " ".join([n.destinatario.texto if n.destinatario else "", *[c.texto for c in n.condiciones],
                         n.consecuencia.texto])

    pm = _match([core(n) for n in pred.normas], [core(n) for n in gold.normas])
    p2g = {pred.normas[i].id: gold.normas[j].id for i, j in pm}
    mod_ok = sum(pred.normas[i].modalidad == gold.normas[j].modalidad for i, j in pm)
    exc_ok = sum(
        (pred.normas[i].excepcion_de and p2g.get(pred.normas[i].excepcion_de)) == gold.normas[j].excepcion_de
        for i, j in pm
    )
    res["normas"] = {
        "pred": len(pred.normas),
        "gold": len(gold.normas),
        "aligned": len(pm),
        "modalidad_ok": mod_ok,
        "excepcion_ok": exc_ok,
    }
    if source is not None:
        pc, gc = coverage(pred, source), coverage(gold, source)
        res["content"] = {"inter": len(pc & gc), "pred": len(pc), "gold": len(gc)}
    return res


def prf(tp: int, fp: int, fn: int) -> dict:
    p = tp / (tp + fp) if tp + fp else 0.0
    r = tp / (tp + fn) if tp + fn else 0.0
    return {"p": round(p, 3), "r": round(r, 3), "f1": round(2 * p * r / (p + r), 3) if p + r else 0.0}


# ---------------------------------------------------------------- tier C


def agreement(a: Extraccion, b: Extraccion) -> float:
    """Symmetric atom-level F1 between two extractions (type-aware)."""
    tp = fp = fn = 0
    for kind in ATOM_FIELDS:
        x = [t for _, k, t in atoms(a) if k == kind]
        y = [t for _, k, t in atoms(b) if k == kind]
        m = len(_match(x, y))
        tp, fp, fn = tp + m, fp + len(x) - m, fn + len(y) - m
    return prf(tp, fp, fn)["f1"] if tp + fp + fn else 1.0


# ---------------------------------------------------------------- report


STRUCTURE = ("destinatario", "condicion", "consecuencia", "termino_abierto")  # needs a model
SURFACE = ("plazo", "cuantia", "referencia")  # fixed surface form: rules.py can do it


def load_gold(gold_dir: Path) -> dict[str, Extraccion]:
    gold = {}
    for f in sorted(gold_dir.glob("*.jsonl")):
        for line in f.open():
            if line.strip():
                d = json.loads(line)
                gold[d["apartado_id"]] = Extraccion.model_validate(d["extraccion"])
    return gold


def evaluate(results: list, apartados: dict[str, Apartado], gold: dict[str, Extraccion]) -> dict:
    by_model = defaultdict(list)
    for r in results:
        by_model[r.model].append(r)

    report = {}
    sample0 = {}  # (model, apartado) -> extraction, for cross-model agreement
    for model, rs in by_model.items():
        A = defaultdict(int)
        B = defaultdict(lambda: defaultdict(int))
        samples = defaultdict(list)
        worst = []
        for r in rs:
            A["outputs"] += 1
            A["valid"] += r.ok
            A["repaired"] += r.ok and r.repairs > 0
            if not r.ok:
                continue
            ex = Extraccion.model_validate(r.extraccion)
            samples[r.apartado_id].append(ex)
            src = apartados[r.apartado_id].texto
            g = grounding(ex, src)
            for k in ("spans", "exact", "near", "discontinuous", "reconstructed", "invented", "ungrounded"):
                A[k] += g[k]
            if g["ungrounded"]:
                worst.append({"apartado": r.apartado_id, "sample": r.sample, "examples": g["ungrounded_examples"]})
            for k, v in {**values(ex), **cue_recall(ex, src)}.items():
                A[k] += v
            if r.sample == 0:
                sample0[(model, r.apartado_id)] = ex
                if r.apartado_id in gold:
                    A["gold_apartados"] += 1
                    for kind, counts in compare(ex, gold[r.apartado_id], src).items():
                        for k, v in counts.items():
                            B[kind][k] += v

        cons = [
            agreement(x, y)
            for exs in samples.values()
            if len(exs) > 1
            for x, y in itertools.combinations(exs, 2)
        ]
        per_ap_cons = {
            ap: round(st.mean(agreement(x, y) for x, y in itertools.combinations(exs, 2)), 3)
            for ap, exs in samples.items()
            if len(exs) > 1
        }
        nb = B.pop("normas", {})
        cb = B.pop("content", {})
        tot = {k: sum(B[kind][k] for kind in B) for k in ("tp", "fp", "fn")}
        group = lambda kinds: prf(**{k: sum(B[kind][k] for kind in kinds if kind in B) for k in ("tp", "fp", "fn")})
        report[model] = {
            "A_reference_free": {
                "validity": round(A["valid"] / A["outputs"], 3) if A["outputs"] else None,
                "repair_rate": round(A["repaired"] / A["outputs"], 3) if A["outputs"] else None,
                "grounded_exact": round(A["exact"] / A["spans"], 3) if A["spans"] else None,
                "non_verbatim_spans": round(A["ungrounded"] / A["spans"], 4) if A["spans"] else None,
                "hallucinated_spans": round(A["invented"] / A["spans"], 4) if A["spans"] else None,
                "span_classes": {k: A[k] for k in ("exact", "near", "discontinuous", "reconstructed", "invented")},
                "value_accuracy": round(A["value_ok"] / max(1, A["value_ok"] + A["value_wrong"]), 3),
                "duration_cue_recall": round(A["dur_hit"] / A["dur_cues"], 3) if A["dur_cues"] else None,
                "reference_cue_recall": round(A["ref_hit"] / A["ref_cues"], 3) if A["ref_cues"] else None,
                "exception_links_per_cue": round(A["exc_links"] / A["exc_cues"], 3) if A["exc_cues"] else None,
                "normas_per_modal_cue": round(A["normas"] / A["modal_cues"], 3) if A["modal_cues"] else None,
                "raw": dict(A),
            },
            "B_gold": {
                "apartados": A["gold_apartados"],
                "micro": prf(**tot) if A["gold_apartados"] else None,
                "structure": group(STRUCTURE) if A["gold_apartados"] else None,
                "surface": group(SURFACE) if A["gold_apartados"] else None,
                "content": prf(cb["inter"], cb["pred"] - cb["inter"], cb["gold"] - cb["inter"]) if cb.get("gold") else None,
                "per_type": {k: prf(**v) for k, v in B.items()},
                "modalidad_acc": round(nb["modalidad_ok"] / nb["aligned"], 3) if nb.get("aligned") else None,
                "excepcion_acc": round(nb["excepcion_ok"] / nb["aligned"], 3) if nb.get("aligned") else None,
                "norma_alignment_recall": round(nb["aligned"] / nb["gold"], 3) if nb.get("gold") else None,
                "raw_normas": dict(nb),
            },
            "C_stability": {
                "self_consistency": round(st.mean(cons), 3) if cons else None,
                "least_stable": sorted(per_ap_cons.items(), key=lambda kv: kv[1])[:10],
            },
            "worst_grounding": worst[:10],
        }

    models = list(by_model)
    cross = {}
    for m1, m2 in itertools.combinations(models, 2):
        common = [ap for (m, ap) in sample0 if m == m1 and (m2, ap) in sample0]
        if common:
            cross[f"{m1} vs {m2}"] = round(st.mean(agreement(sample0[(m1, ap)], sample0[(m2, ap)]) for ap in common), 3)
    report["_cross_model_agreement"] = cross
    return report


def rules_report(apartados: dict[str, Apartado], gold: dict[str, Extraccion]) -> dict:
    """Rules-only baseline (rules.py) on the surface atom types, against gold."""
    from . import rules

    B = defaultdict(lambda: defaultdict(int))
    vals = {"ok": 0, "wrong": 0}
    for ap, g in gold.items():
        pred = rules.as_extraccion(apartados[ap].texto, ap)
        for kind, counts in compare(pred, g).items():
            if kind in SURFACE:
                for k, v in counts.items():
                    B[kind][k] += v
        pq = [q for n in pred.normas for q in [*n.plazos, *n.cuantias]]
        gq = [q for n in g.normas for q in [*n.plazos, *n.cuantias]]
        for i, j in _match([q.texto for q in pq], [q.texto for q in gq]):
            vals["ok" if pq[i].valor == gq[j].valor else "wrong"] += 1
    tot = {k: sum(B[kind][k] for kind in B) for k in ("tp", "fp", "fn")}
    return {"surface": prf(**tot), "per_type": {k: prf(**v) for k, v in B.items()},
            "value_accuracy": round(vals["ok"] / max(1, vals["ok"] + vals["wrong"]), 3)}


def to_markdown(report: dict) -> str:
    rows = [
        "| model | valid | non-verbatim | invented | value acc | dur. recall | ref. recall | atom F1 | structure F1 | surface F1 | content F1 | modalidad | excepción | self-cons. |",
        "|---|---|---|---|---|---|---|---|---|---|---|---|---|---|",
    ]
    for m, r in report.items():
        if m.startswith("_"):
            continue
        a, b, c = r["A_reference_free"], r["B_gold"], r["C_stability"]
        f1 = b["micro"]["f1"] if b["micro"] else "–"
        cf1 = b["content"]["f1"] if b.get("content") else "–"
        rows.append(
            f"| {m} | {a['validity']} | {a['non_verbatim_spans']} | {a['hallucinated_spans']} | {a['value_accuracy']} | "
            f"{a['duration_cue_recall']} | {a['reference_cue_recall']} | {f1} | "
            f"{b['structure']['f1'] if b.get('structure') else '–'} | {b['surface']['f1'] if b.get('surface') else '–'} | "
            f"{cf1} | {b['modalidad_acc']} | {b['excepcion_acc']} | {c['self_consistency']} |"
        )
    if report.get("_cross_model_agreement"):
        rows += ["", "Cross-model agreement: " + json.dumps(report["_cross_model_agreement"])]
    return "\n".join(rows) + "\n"


# ---------------------------------------------------------------- per-trace scores (Langfuse)


def trace_scores(trace_id: str | None, ex: Extraccion | None, source: str, gold: Extraccion | None,
                 repairs: int = 0, error: str | None = None) -> dict:
    """Score one extraction trace. Same metric code as the batch report, so they can't diverge."""
    if ex is None:
        s = {"valid": 0}
        tracing.score(trace_id, "valid", 0, comment=(error or "")[:500])
        return s
    g, v, c = grounding(ex, source), values(ex), cue_recall(ex, source)
    s = {
        "valid": 1,
        "repairs": repairs,
        "normas": len(ex.normas),
        "spans": g["spans"],
        "ungrounded_spans": g["ungrounded"],
        "invented_spans": g["invented"],
        "reconstructed_spans": g["reconstructed"],
        "value_wrong": v["value_wrong"],
        "duration_cue_recall": c["dur_hit"] / c["dur_cues"] if c["dur_cues"] else None,
        "reference_cue_recall": c["ref_hit"] / c["ref_cues"] if c["ref_cues"] else None,
    }
    if gold is not None:
        cmp_ = compare(ex, gold, source)
        nb = cmp_.pop("normas")
        cb = cmp_.pop("content")
        s["gold_content_f1"] = prf(cb["inter"], cb["pred"] - cb["inter"], cb["gold"] - cb["inter"])["f1"]
        tot = {k: sum(x[k] for x in cmp_.values()) for k in ("tp", "fp", "fn")}
        s["gold_f1"] = prf(**tot)["f1"]
        s["gold_modalidad_acc"] = nb["modalidad_ok"] / nb["aligned"] if nb["aligned"] else 0.0
        s["gold_norma_recall"] = nb["aligned"] / nb["gold"] if nb["gold"] else None
    comments = {"ungrounded_spans": json.dumps(g["ungrounded_examples"], ensure_ascii=False)[:1000]}
    for k, val in s.items():
        tracing.score(trace_id, k, val, comment=comments.get(k))
    return s
