# Evals

Principle: **every metric is itself tested** (`tests/test_evals.py`): gold must score perfectly, and a known
corruption must be caught. A metric that has never failed on purpose isn't trusted.

## Extraction (`boe2lean eval`)

| tier | metric | what it catches | needs gold? |
|---|---|---|---|
| A | validity, repair rate | malformed JSON / schema violations | no |
| A | **hallucinated spans** | span not verbatim in source (rapidfuzz ≥95 counted as "near") | no |
| A | value accuracy | `valor` disagrees with the number written in the span ("seis meses" → 6) | no |
| A | duration / reference cue recall | durations ("veinte días") and citations ("artículo 48.4", "Ley 3/2012", "convenio colectivo") in the source not covered by a plazo/cuantía or referencia atom | no |
| A | exception links per cue, normas per modal cue | under/over-segmentation (ratios, not recall: watch for drift between models) | no |
| B | span P/R/F1 per atom type (token-F1 ≥ 0.5, greedy 1:1) | missed or spurious atoms | yes |
| B | modalidad accuracy, exception-link accuracy, norma alignment recall | wrong deontic type, wrong exception graph, missed normas | yes |
| C | self-consistency (k samples, T>0) | unstable apartados: an RQ2 ambiguity signal, not only a model defect | no |
| C | cross-model agreement | model-specific bias | no |

Gold F1 is also reported in two groups: **structure** (destinatario, condición, consecuencia, término abierto:
needs a model) and **surface** (plazo, cuantía, referencia: fixed form). `boe2lean eval` adds the **rules-only
baseline** (`rules.py`, no model) on the surface group, so the paper can say what the LLM adds over regexes.
Systems are named `<model>+think|nothink@<prompt>[@T<temp>]`.

Calibration of the reference-free detectors: run on gold; gold must reach ≥0.9 cue recall (enforced by tests).
Known noise: a `computo` span containing an article number ("artículo 48.4") counts as `value_missing`.

**Gold** (`data/gold/`): `seed_silver.jsonl` has 8 apartados / 28 normas (arts. 14, 59), annotated by Claude,
status *silver* until the labour lawyer reviews it. Generated from `scripts/build_seed_gold.py`, which refuses
ungrounded spans. Never use gold apartados as few-shot examples.

## OCR (`boe2lean ocr-eval`)

Ground truth = the BOE **XML**, not the PDF. Unit = normative paragraph (≥40 chars, amendment notes excluded:
the PDF lays them out differently, so page-level comparison measured layout, not reading; the first version did
that and the `textlayer` baseline scored 6.6% CER, which is how it was caught).

- The born-digital text layer is used only to *locate* which paragraphs lie entirely on each page; paragraphs
  split across pages are skipped for every engine alike.
- Each engine is scored on those paragraphs; a paragraph it cannot find counts as fully wrong (no silent drops).
- Metrics, char/word-weighted: CER, WER, **number recall/precision** (digit tokens like `48.4`, `2/2015`: an OCR
  error here changes the law), citation recall.
- `textlayer` is the sanity baseline: it must stay ≈0 CER (0.0001 on 15 random pages at 2026-12-03).

Engines: `textlayer`, `tesseract` (needs `tesseract-data-spa`), `vlm:<provider>:<model>` (e.g. `vlm:hf:Qwen/Qwen3-VL-8B-Instruct`).
