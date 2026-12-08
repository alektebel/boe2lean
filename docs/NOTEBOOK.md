# Lab notebook

## 2026-12-03 — first local runs (Qwen3.6-35B-A3B, Unsloth UD-IQ4_XS, Ollama, RTX 5060 Laptop 8 GB)

**Throughput.** Ollama's automatic layer split put ~1 GB on the GPU → 4 tok/s. `num_gpu=16` → 26 tok/s
(7.1/8 GB VRAM). Extraction: ~67 s/apartado without reasoning (≈1.4k output tokens), ~274 s with reasoning
(≈5.6k tokens). Full ET (438 apartados): ≈8 h nothink, ≈33 h think. OCR: ~2 min/page.

**Extraction, prompt v1, 8 silver-gold apartados (arts. 14, 59), k=1:**

| variant | non-verbatim | invented | value acc | ref. recall | atom F1 | content F1 | modalidad |
|---|---|---|---|---|---|---|---|
| nothink | 5.3% | 0 | 0.78 | 0.75 | 0.56 | 0.87 | 0.84 |
| think   | 0   | 0 | 1.00 | 1.00 | 0.73 | 0.82 | 0.85 |

Agreement between the two variants: 0.56.

Observations
- No invented words in either variant. All non-verbatim spans were **ellipsis resolution** (a14.1: "ni de dos
  meses" rebuilt as a full clause) or **"..." gaps** (a59.1). Ellipsis → candidate RQ2 category.
- Atom F1 is depressed by a **guideline ambiguity**, not only model error: where the condición/consecuencia
  boundary falls (a59.4: subject+verb as consecuencia vs. verb+term). Content F1 (boundary-insensitive) is high.
  → write explicit boundary rules into the guidelines *and* re-check the gold against them (prompt v2).
- Real errors: `dias` for `dias_habiles` (needs the next sentence), "hábiles" tagged as open term, definition
  labelled obligación.
- Reasoning: +17 pts atom F1, perfect values/references, no verbatim violations, but 4× slower and slightly lower
  content F1. Decide per task, measure on more gold first (8 apartados is too few to conclude).
- Caveat: prompt v2 will be tuned on these 8 apartados → they become dev set; need held-out gold for claims.

**OCR, 10 random pages (146 normative paragraphs):** Qwen3.6 vision CER 0.0001, numbers/citations 100%,
identical to the text-layer baseline → **the clean-PDF benchmark is saturated**; both sit at the XML↔PDF noise
floor. It cannot rank engines. Next: degraded renders (scan simulation: low dpi, blur, noise, skew, JPEG) and real
scanned gazettes.

## 2026-12-04 — rules baseline + prompt v2 (hybrid)

Dev set = the 8 silver gold apartados (v2 boundary rules were written looking at them: optimistic).

| system | atom F1 | structure F1 | surface F1 | content F1 | value acc | ref recall | modalidad | excepción | invented | s/apartado |
|---|---|---|---|---|---|---|---|---|---|---|
| rules only (no model) | – | – | **0.895** | – | 1.0 | – | – | – | 0 | ~0 |
| v1 nothink | 0.558 | 0.526 | 0.687 | 0.871 | 0.778 | 0.75 | 0.84 | 0.92 | 0 | ~67 |
| v1 think | **0.730** | **0.714** | 0.788 | 0.816 | 1.0 | 1.0 | 0.85 | 0.80 | 0 | ~274 |
| v2 nothink (model structure + rules) | 0.674 | 0.613 | **0.895** | 0.868 | 1.0 | 1.0 | **0.889** | 0.852 | 1 span | **~26** |

- Regexes beat the model on plazos/cuantías/referencias (0.895 vs 0.69–0.79 F1) and never get a value wrong.
- v2 is 2.5× faster than v1 nothink (462 vs 1083 output tokens): the model no longer writes numeric atoms.
- Condición is the weakest type (F1 0.42). In a59.5 the model left "El plazo" as a condición, violating rule 4.
- New failure class: **ellipsis resolution that adds a word**. In a59.4, "el plazo de caducidad a todos los efectos" became
  "se computará a todos los efectos" (verb invented to fill the elided predicate). This is the first `invented` span;
  it fits the RQ2 ellipsis category, together with a14.1's "ni de dos meses" reconstruction.
- Reasoning-on v1 is still best on structure. Next candidate: v2 + think.

### v2 + think (2026-12-04): worse, not better

| system | atom F1 | structure F1 | condición F1 | content F1 | normas pred/gold | modalidad | excepción |
|---|---|---|---|---|---|---|---|
| v2 nothink | 0.674 | 0.613 | 0.415 | 0.868 | 31/28 | 0.889 | 0.852 |
| v2 think | 0.592 | 0.481 | **0.0** | 0.607 | **19/28** | 0.933 | 0.933 |

With reasoning on and the structure-only schema, the model **leaves out optional fields and whole normas**: no
condiciones anywhere, subjects folded into the consecuencia (a14.2: 1 norma where gold has 5), trailing
periods. Modalidad/excepción look better only because fewer, easier normas got aligned. v1+think, with the
same model, filled condiciones. Hypothesis: with grammar-constrained decoding after a long reasoning trace,
optional (non-required) arrays get skipped. Test: make every field required (empty list allowed).
Reasoning text was not cached, so it can't be checked; llm.py now caches `thinking` too.

### v2r: every schema field required (2026-12-05) — hypothesis confirmed

| system | atom F1 | structure F1 | condición F1 | surface F1 | content F1 | normas pred/aligned/gold | modalidad | excepción | invented |
|---|---|---|---|---|---|---|---|---|---|
| v1 think | 0.730 | 0.714 | 0.591 | 0.788 | 0.816 | 28/20/28 | 0.85 | 0.80 | 0 |
| v2 nothink | 0.674 | 0.613 | 0.415 | 0.895 | 0.868 | 31/27/28 | 0.889 | 0.852 | 1 |
| v2 think | 0.592 | 0.481 | 0.0 | 0.895 | 0.607 | 19/15/28 | 0.933 | 0.933 | 0 |
| **v2r think** | **0.812** | **0.787** | **0.772** | 0.895 | 0.955 | 25/25/28 | 0.92 | 0.88 | 0 |
| **v2r nothink** | 0.701 | 0.654 | 0.590 | 0.895 | **0.964** | 30/25/28 | 0.92 | 0.84 | **0 (all 108 spans exact)** |

- Making optional fields required in the decoding grammar brought condiciones back (think: 0.0 → 0.77) and
  normas (19 → 25). It also helps without reasoning (+0.04 structure, content 0.87 → 0.96, no non-verbatim span).
  Methodological finding for the paper: **with constrained decoding, optional schema fields are silently
  skipped**, and the effect is far stronger with reasoning on.
- v2r is the default prompt from now on. Dev-set caveat still applies (8 apartados, rules tuned on them).
- Throughput: the laptop heat-soaks under hours of load (CPU 96 °C, ~60% of layers on CPU, GPU power-capped,
  8.7 GB swap): 21 → ~5 tok/s. v2r think took 5–16 min per apartado at the end. Long runs belong on the 16 GB PC.

## 2026-12-05 — API models via QDivZero (`qdiv:` provider), prompt v2r, 8 dev apartados

Provider: `https://api.qdiv0.com/v1`, key `$QDIV_key`. Strict `json_schema` output is honoured (so the v2r
required-fields fix applies). Qwen4 always reasons (enable_thinking=false is ignored). ~5 s per apartado, parallel.

| system | atom F1 | structure F1 | condición F1 | content F1 | modalidad | excepción | normas p/aligned/g | invented |
|---|---|---|---|---|---|---|---|---|
| **kimi-k3** (subscription) | **0.891** | **0.890** | **0.879** | 0.965 | 0.929 | 0.929 | 29/28/28 | 0 |
| qwen3.6-35b (unlimited) | 0.844 | 0.830 | 0.800 | 0.964 | 0.923 | 0.885 | 26/26/28 | 0 |
| deepseek-v4.1-flash (subscription) | 0.833 | 0.817 | 0.788 | **0.974** | 0.880 | 0.920 | 29/25/28 | 0 |
| local qwen3.6 think v2r | 0.812 | 0.787 | 0.772 | 0.955 | 0.920 | 0.880 | 25/25/28 | 0 |
| glm-5.3 (subscription) | 0.811 | 0.789 | 0.762 | 0.965 | **0.960** | 0.880 | 26/25/28 | 0 |
| qwen4-35b (unlimited) | 0.807 | 0.781 | 0.741 | 0.967 | 0.889 | 0.889 | 28/27/28 | 0 |
| qwen-3.8-27b (unlimited) | 0.802 | 0.776 | 0.712 | 0.966 | 0.893 | 0.929 | 28/28/28 | 0 |
| local qwen3.6 nothink v2r | 0.701 | 0.654 | 0.590 | 0.964 | 0.920 | 0.840 | 30/25/28 | 0 |

- n = 8 apartados / 28 normas: differences under ~0.05 are noise. Qwen4 is **not** better than Qwen3.6 here.
- No model invents text under v2r; content F1 is ~0.96–0.97 for all: remaining errors are boundaries/segmentation.
- Same model, API vs local: API qwen3.6 (0.844) > local think (0.812): different quant/serving (local is IQ4_XS).
- Full runs started: qwen4-35b (free, unlimited) and kimi-k3 (second family for RQ3). The local run was stopped at
  13/438 (laptop at 98 °C).

## 2026-12-05 — full Estatuto, two free models (QDivZero `unlimited:`), prompt v2r

Both runs cover **438/438 apartados** after retrying 10 truncated outputs (long apartados: on API models the
8192-token budget also holds the reasoning; extract.py now re-asks from scratch with 32k when JSON is cut off).
Kimi K3 run stopped at 12 (paid; user decision: only free models — `llm.check_free`).

| | qwen3.6-35b | qwen4-35b |
|---|---|---|
| normas | 1847 | 1841 |
| spans | 5872 | 5759 |
| invented spans | 1 (0.02%) | 1 (0.02%) |
| non-verbatim spans | 0.15% | 0.10% |
| text covered by destinatario/condición/consecuencia (mean per apartado) | 96.3% | 96.1% |
| apartados < 50% covered | 4 | 5 |
| exception links | 104 | 100 |
| open terms (vaguedad / discrecionalidad / remisión convenio / otro) | 424 / 48 / 39 / 46 | 396 / 45 / 39 / 35 |

Modalidad (qwen3.6): obligación 637, permiso 335, efecto 302, definición 254, derecho 166, prohibición 131, nulidad 22.

- Cross-model agreement (atom F1 between the two): mean **0.90**, median 0.92. Both are Qwen: agreement
  between families will be lower; this is an upper bound, not evidence of correctness.
- Least agreement (RQ2 candidates to inspect): a8.1 (0.40), a89.3, a42.4, a35.3, DA 8ª, a1.1, a26.4;
  by article: a69, a1, a8, a36, a26, a63, a85. Biggest segmentation disagreement: a47.3 (39 vs 30 normas).
- ~400–460 open-textured terms over 1840 normas: one per ~4 normas, the first rough RQ1/RQ2 number.
  Unvalidated: needs held-out gold before it goes in the paper.

## 2026-12-06 — Lean step started

- Installed Lean 4.36.0 (elan). Project in `lean/` (lake), library `LexBOE` (core only).
- **Art. 14 by hand** (`lean/ET/A14.lean`): 13 normas, 3 open-term bits, 10 test cases, all pass.
  Findings while formalizing:
  - «En las empresas de menos de veinticinco… no podrá exceder de tres meses» is an *unmarked* exception
    to the two-month rule: read literally, both apply and 3 months in a 10-person firm is illegal. Needs
    an implicit lex specialis (`implicita := true`), counted.
  - «se reducirá en esta misma proporción» (fixed-term < 6 months) is ambiguous about the base (one month
    vs. the general limit): 25 days of trial on a 4-month contract is legal under one reading only.
  - «salvo que se justifique en el propio convenio» and «motivos no relacionados» → interpretation-dependent
    verdicts, as designed.
- **Automatic pilot** (qdiv unlimited qwen3.6-35b, N=5): arts 21, 38, 59 → 3/3 compile, all `texto`
  verbatim, 12–16 tests each, 2 attempts max. 3–11 min per article. First-attempt failures were empty
  answers (no code block), fixed by the repair turn.
  Quality issues seen: definitions with constant `conducta` (compile but say nothing → `vacuas` stat);
  some invented ambiguities (art 38 «de común acuerdo» as result vs. means); a definition («se considerará
  terminado el contrato») not wired into the rule that uses it.
- Caveat: the model writes its own test cases, so passing tests shows internal consistency, not fidelity.
  Fidelity still needs independent test cases + back-translation (design step 5).
- Full run started: all 125 articles except 14, tag `et-qwen36`, log `data/reports/run-formalize-qwen36.log`.

## 2026-12-06 — Whole Estatuto in Lean (qwen3.6, free)

Tag `et-qwen36`, files `lean/Gen/et-qwen36/`, rows `data/formal/et-qwen36.jsonl`. All 125 articles except
art. 14 (hand-written example) → **125/125 compile**, re-checked file by file: no sorry/axiom/native_decide,
all test cases pass.

| | |
|---|---|
| Lean rules (normas) | 1549, 100% with verbatim `texto` |
| vs. step-2 extraction (1830 normas) | 0.85 |
| Open-term bits (`Lectura`) | 352; 244 of the 1587 tests are interpretation-dependent |
| Implicit exceptions (`implicita`) | 2 |
| Rules with constant conducta (`vacuas`) | 354 (23%) |
| `-- NO FORMALIZADO` notes | 86 |
| `-- ref:` external/internal refs left opaque | 189 |
| Attempts | 1: 62 articles, 2: 33, 3: 18, 4: 9, 5: 3 |
| Model time | 13.7 h total (≈6.5 min/article, 4 in parallel) |

Pipeline problems found and fixed:
- 39% of calls returned no code: the model's reasoning used the whole 32k budget. `enable_thinking=false`
  (now sent via `chat_template_kwargs`) works on short prompts but is ignored on long ones. Fix: on an empty
  answer retry with a 64k budget and a new sample index (the old retry replayed the cached empty answer).
- DNS failures / read timeouts on the provider: `--retry-failed` reruns only failed articles from the cache.
- Unclosed code fences (answer cut off) now parsed.

What "compiles" does not show:
- **Completeness**: long articles are under-covered: a51 27/84 normas, a37 26/70, a41 27/55, a47 42/85,
  a48 24/48, a40 31/53. The model drops sub-rules (a48: whole sets of distribution/fallecimiento rules,
  listed in a NO FORMALIZADO note). Split long articles by apartado next time.
- **Fidelity**: tests are written by the same model, so they show internal consistency only.
- 23% vacuous rules (definitions and effects with `conducta := fun _ => true`).
- Implicit exceptions: only 2 marked, though art. 14 alone has one; the model likely misses unmarked
  lex specialis.

NO FORMALIZADO notes, first pass at a taxonomy (RQ1): pure remissions to other articles/laws; programmatic or
purpose clauses («fomento de la corresponsabilidad», «para solventar de manera efectiva»); weighing criteria
(«carga excesiva», principles of neutrality/proportionality); procedural/institutional rules (composition
of committees, court procedure, register decisions); working-days arithmetic (hábiles); content of
documents; repealed letters; and omissions for length.

## 2026-12-06 — Anomaly search over the formalized Estatuto

`boe2lean anomalies --tag et-qwen36` (`conflicts.py` + `lean/LexBOE/Analisis.lean`): per article, 1000 random
`Caso`s (Bools at random, Nats around every threshold in the file) × up to 8 readings; counts per rule and
per pair. Output `data/formal/et-qwen36-anomalias.jsonl`. ~2.5 min for all 125 articles.

Getting from noise to signal took six fixes, each worth reporting as method:
1. Permission+prohibition "both triggered" is not a conflict → require that *everything* the permission
   allows is prohibited (63 → …).
2. Rules with constant `conducta` clash with everything → excluded from pairs.
3. Counts were multiplied by the number of readings → normalized.
4. Dilemmas: require expected joint compliance ≥ 6 under independence; same chance test for conflicts.
5. Remedy (contrary-to-duty) rules — «si el preaviso es menor, podrá rechazar» — look like dilemmas: when
   both apply, one is always breached. Classified apart as REPARADORA.
6. Two sampler bugs: strided reading subsample fixed the same bits (fake "always excepted" rules); a
   comment-stripping regex dropped most thresholds (35 fake unreachable rules).

Result: **1 conflict, 0 dilemmas, 0 dead rules, 5 remedy rules.**
- **Art. 52 a)** (real): «podrá extinguirse por ineptitud … conocida o sobrevenida con posterioridad a su
  colocación» vs. «la ineptitud existente con anterioridad al cumplimiento de un periodo de prueba no podrá
  alegarse». Pre-existing ineptitude discovered after the trial is permitted by one and prohibited by the
  other; the text does not mark the second as an exception. Proved in `lean/Hallazgos/A52_ineptitud.lean`.
  Same pattern as art. 14 (unmarked lex specialis) → candidate finding type for RQ4.
- Remedy rules: arts 11 (artifact: alternancia + prácticas at once), 33.11, 35.1, 75.7, DA 8ª
  (comply-or-explain: «no menos del cuarenta por ciento» / «se proporcionará una explicación motivada»).
- Hand-checked false positive kept as a warning: art. 37.6 (two reduction-of-hours rights overlap only at
  exactly ½; sampling rarely hits it).

Limits: random sampling, not exhaustive; random cases can combine impossible facts (two contract types at
once); only within one article. An SMT encoding would make it exhaustive; cross-article needs shared facts.

## 2026-12-06 — Ranking open terms; first case-law layer

**Sensitivity** (`sensitivity.py`, `LexBOE.sensibilidad`): per article, 300 sampled cases × all readings;
for each `Lectura` bit, in how many cases flipping only that bit changes the result (infringed rules +
effects). 352 bits, 111 s. Ranked list: `data/interpretacion/objetivos.md`.
- Top: dismissal (arts 49, 52–55: «motivos no relacionados con el embarazo», «faltas repetidas e
  injustificadas», «transgresión de la buena fe contractual»), overtime for «otros daños extraordinarios y
  urgentes» (35.3), «razones objetivas» (34.8), cesión ilegal (43), «causa justificada de temporalidad» (15).
- **94 of 352 bits (27%) never change any result**: open terms the model declared but no rule depends on
  them in a way that matters. Another quality measure of the automatic formalization.
- Caveat: a 100% score can mean the model put the bit in every rule's condition, not that the term is
  central in practice.

**Case-law layer** (`LexBOE.veredictoBajo`: verdict over the readings an interpretation admits):
- CENDOJ terms: personal consultation only; no bulk download and no database building without the
  CGPJ reuse procedure. So the layer stores citations + a one-line thesis, never ruling texts
  (`data/interpretacion/doctrina.jsonl`).
- **Art. 43 (cesión ilegal)**, `lean/Interpretacion/A43_cesion.lean`: STS 458/2023, 957/2023, 30/2022
  (control/organización/dirección test) and 873/2019 (real company does not exclude it). Text only:
  `.interpretativo`; with doctrine: decided by one new fact, `contratistaDirige`. Also exposed a
  doc/use mismatch in the generated file (`mediosNecesarios`).
- **Art. 52 a)**: STS Pleno 177/2022 (ECLI:ES:TS:2022:1015) defines ineptitude (permanent low performance,
  origin in the worker, not voluntary). No TS doctrine found on the trial-period sentence, so the
  formal clash (`lean/Hallazgos/A52_ineptitud.lean`) stays open in the case law found.
- All citations verified only against secondary sources so far.
