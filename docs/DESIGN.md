# boe2lean — design

Decisions settled in the design interview of 2026-12-02/03. Change them here, explicitly, never silently.

## Goal and audience
Research, not product: **how much of Spanish legislation survives formalization, and why the rest fails.**
Outputs: a paper (target JURIX 2027; verify dates) and a public benchmark (code MIT, data CC-BY 4.0,
GitHub + Hugging Face, ~20% private held-out split). Repo private until submission.

## Research questions (pre-registered, fixed before full runs)
- **RQ1** What share of the Estatuto de los Trabajadores keeps its structure when formalized (coverage × definedness of legal atoms)?
- **RQ2** Which kinds of indeterminacy drive failure (vagueness, discretion, remission to convenio, external references, syntactic ambiguity)?
- **RQ3** How faithful are LLM formalizations (vs. lawyer, test cases), and how does it vary across models?
- **RQ4** Substantive findings: provisions in conflict under every reading, decisive open-textured terms, dead references.

## Corpus
- Pilot: **Estatuto de los Trabajadores** (RDL 2/2015, `BOE-A-2015-11430`), text in force at run date.
- Unit: **apartado** (438 at 2026-12-03), reported grouped by article.
- Included: articles, disposiciones adicionales and finales. Excluded: transitorias, derogatoria, artículo único.
- Amendment notes are metadata, never normative text.
- Then scale to consolidated legislation in force via the BOE open-data API.

## Pipeline
1. **Fetch + segment** (`boe.py`, `segment.py`): XML → apartados (version in force at `as_of`).
2. **Atom extraction**, hybrid since prompt v2 (2026-12-04):
   - `rules.py` (no model): plazos, cuantías, referencias, which have a fixed surface form. Also the paper's baseline.
   - `extract.py` (model, Qwen 3.6 local via Ollama): structure only: normas, modalidad, destinatario,
     condiciones, consecuencia, open terms, exception links, with explicit boundary rules. Rule atoms are
     attached to normas by position. v1 (model extracts everything) is kept for comparison.
   - Every span verbatim (`schema.py`), which anchors the coverage metric in the text, not in the Lean.
3. **OCR** (`ocr.py`): not needed for consolidated XML; built for historical scanned gazettes. Evaluated on
   PDF↔XML pairs where the XML is free ground truth.
4. **Formalization** (`formalize.py`, `boe2lean formalize`): one Lean file per article on top of `LexBOE`, with the
   hand-formalized art. 14 (`lean/ET/A14.lean`) as worked example and the step-2 extraction as a hint.
   Compile→repair loop, N=5. Accepted = compiles, no sorry/axiom/native_decide, ≥1 test case, all tests pass
   (`by decide +kernel`). Output: `lean/Gen/<tag>/`, rows in `data/formal/<tag>.jsonl`. ≥2 model families still to do.
5. **Fidelity**: test cases (primary; gold only when lawyer-validated, else silver) + back-translation judged by a
   *different* model family (scale) + lawyer sample (calibration).
6. **Plain scripts, not Lean**, for dead/circular references.

## Lean design
- Lean 4 core, pinned toolchain (v4.36.0, `lean/lean-toolchain`), no Mathlib; Batteries not needed so far.
  Money in cents (`Nat`), durations in days (mes = 30, año = 365: a stated approximation).
- As built (`lean/LexBOE/Basico.lean`): `Norma σ` = id, modalidad, supuesto/conducta as `σ → Bool` (so test cases
  are decidable), `excepcionDe : List String`, `implicita` flag for exceptions the text does not mark
  (lex specialis), verbatim `texto`. Each article defines its own `Caso` (facts) and `Lectura` (one Bool per
  open-term occurrence); `veredicto` evaluates a claim over every reading → robusto / contradictorio /
  interpretativo.
- **Deep embedding**: inductive `Norma` + `interpreta : Lectura → Norma → Prop`; atoms ↔ constructors, so coverage
  is computed syntactically.
- Open-textured terms: **one opaque parameter per occurrence** inside `Lectura`; identifying two occurrences is an
  explicit, counted axiom. Verdicts: robust (∀ readings), interpretation-dependent, contradictory (∀ ¬).
- Defeasibility: **explicit exception markers only**, Catala-style default semantics; unresolved conflicts are
  reported (RQ4), never auto-resolved by lex specialis/posterior.
- External references: labelled opaque terms (`externa "LGSS art. 205"`).
- `LexBOE` is hand-designed and **frozen** after hand-formalizing the calibration set:
  arts. 14, 34, 37.3, 38, 49.1, 52, 56, 59.
- Identifiers in Spanish; original text verbatim in comments.

## Budget and people
- Pilot: 2–4 weeks, < €200 API. Project real cost from the calibration run before the full run.
- A labour-law specialist as co-author reviews ~50 samples and validates gold. Recruit from week 1.

## Milestones
1. Repo, BOE fetch + segmentation, Lean install, library draft, RQs. ← extraction + evals done here
2. Calibration (8 articles by hand), freeze library and atom schema, cost projection.
3. Full run, 2 models, test cases, back-translation, lawyer sample.
4. Grading, analysis, paper draft.
