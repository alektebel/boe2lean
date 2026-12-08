<div align="center">

# ⚖️ boe2lean

### How much of Spanish legislation survives formalization in Lean 4?

**From the Boletín Oficial del Estado to machine-checked rules. Pilot corpus: the _Estatuto de los Trabajadores_.**

![Python](https://img.shields.io/badge/python-3.13-3776AB?logo=python&logoColor=white)
![Lean](https://img.shields.io/badge/Lean-4.36.0-5C2D91?logo=lean&logoColor=white)
![uv](https://img.shields.io/badge/managed%20with-uv-DE5FE9)
![Status](https://img.shields.io/badge/status-research%20pilot-orange)
![Articles](https://img.shields.io/badge/ET%20articles%20in%20Lean-125%2F125%20compile-brightgreen)

[Design](docs/DESIGN.md) · [Evals](docs/EVALS.md) · [Lab notebook](docs/NOTEBOOK.md)

</div>

---

## 🧭 What this is

`boe2lean` is a research pipeline. It takes a consolidated Spanish statute from the BOE open-data API, splits it
into **apartados**, extracts their legal atoms (norms, deontic modality, conditions, deadlines, amounts,
references), and has an LLM formalize each article as **Lean 4** code on top of a small hand-designed library,
`LexBOE`. Every generated file must compile and pass its own test cases. We then search the formalized law for
**conflicts, dead rules and decisive open-textured terms**.

The question is less "can an LLM write Lean?" than **which parts of the law resist formalization, and why.**

> [!NOTE]
> This is research, not a product. The target is a paper (JURIX 2027) plus a public benchmark. Gold annotations
> are currently *silver*, pending review by a labour-law specialist.

## 🔬 Research questions

| | Question |
|---|---|
| **RQ1** | What share of the Estatuto keeps its structure when formalized (coverage × definedness of legal atoms)? |
| **RQ2** | Which kinds of indeterminacy drive failure: vagueness, discretion, remission to *convenio*, external references, syntactic ambiguity? |
| **RQ3** | How faithful are LLM formalizations (vs. a lawyer, vs. test cases), and how does that vary across models? |
| **RQ4** | Substantive findings: provisions in conflict under every reading, decisive open terms, dead references. |

## 🛠️ Pipeline

```mermaid
flowchart LR
    A[("🏛️ BOE<br/>open-data API")] -->|XML / PDF| B["📄 fetch + segment<br/><code>boe.py · segment.py</code>"]
    B -->|438 apartados| C{"🧩 atom extraction"}
    C -->|plazos · cuantías · refs| R["📐 rules.py<br/>(regex, no model)"]
    C -->|normas · modalidad ·<br/>condiciones · open terms| L["🤖 extract.py<br/>(LLM)"]
    R --> M["✅ verbatim-grounded<br/>atoms (schema.py)"]
    L --> M
    M --> F["λ formalize.py<br/>LLM → Lean 4<br/>compile ↺ repair ×5"]
    F --> G[("🔒 lean/Gen/&lt;tag&gt;/<br/>1 file per article")]
    G --> X["⚔️ anomalies<br/>conflicts · dilemmas · dead rules"]
    G --> S["🎚️ sensitivity<br/>rank open terms"]
    S --> J["📚 case-law layer<br/>veredictoBajo"]

    O["🖨️ ocr.py<br/>scanned gazettes"] -.->|evaluated on PDF↔XML| B

    classDef model fill:#ede7f6,stroke:#5C2D91,color:#000;
    classDef det fill:#e3f2fd,stroke:#1565c0,color:#000;
    classDef out fill:#e8f5e9,stroke:#2e7d32,color:#000;
    class L,F model;
    class B,R,M,X,S det;
    class G,J out;
```

Every extracted span must appear **verbatim** in the source text, so coverage is measured against the law
itself and not against the generated Lean.

## 📊 Results so far

### Whole Estatuto in Lean (Qwen 3.6, tag `et-qwen36`)

All 125 articles (art. 14 was formalized by hand as the worked example) **compile**, with no `sorry`, `axiom` or
`native_decide`, and every test case passes `by decide +kernel`.

| Metric | Value |
|---|---|
| Lean rules (`Norma`s) | **1 549**, 100 % with verbatim `texto` |
| Coverage vs. extracted normas (1 830) | **0.85** |
| Open-term bits (`Lectura`) | 352 |
| Tests whose result depends on the interpretation | 244 / 1 587 |
| Vacuous rules (constant `conducta`) | 354 (23 %) |
| `-- NO FORMALIZADO` notes | 86 |
| Model time | 13.7 h (≈ 6.5 min/article, 4 in parallel) |

```mermaid
xychart-beta
    title "Compile→repair attempts needed per article (125 articles)"
    x-axis ["1 attempt", "2", "3", "4", "5"]
    y-axis "articles" 0 --> 70
    bar [62, 33, 18, 9, 3]
```

```mermaid
pie showData
    title "Verdicts of the 1 587 generated test cases"
    "Robust under every reading" : 1343
    "Interpretation-dependent" : 244
```

### Atom extraction (8 silver-gold apartados, prompt `v2r`)

| System | Atom F1 | Structure F1 | Surface F1 | Modalidad acc. | Invented spans |
|---|---:|---:|---:|---:|---:|
| Rules only (regex, no model) | — | — | 0.895 | — | 0 |
| Qwen 3.6 35B | 0.844 | 0.830 | 0.895 | 0.923 | ≈0 |
| DeepSeek v4.1 flash | 0.833 | 0.817 | 0.895 | 0.880 | 0 |
| GLM 5.3 | 0.811 | 0.789 | 0.895 | **0.960** | 0 |
| Kimi K3 | **0.891** | **0.890** | 0.895 | 0.929 | 0 |

The regex baseline beats every model on surface atoms (deadlines, amounts, references), so the hybrid pipeline
uses rules for those and the LLM for structure only. Full tables: `data/reports/extraction-*.md`.

### ⚔️ Findings (RQ4)

The anomaly search samples 1 000 random cases × up to 8 readings per article. It found **1 conflict, 0 dilemmas,
0 dead rules and 5 remedy (contrary-to-duty) rules**.

> **Art. 52 a), ineptitude.** One sentence *permits* dismissal for ineptitude «conocida o sobrevenida con
> posterioridad a su colocación». Another *forbids* invoking ineptitude «existente con anterioridad al
> cumplimiento de un periodo de prueba». Pre-existing ineptitude discovered after the trial period is allowed
> by one and forbidden by the other, and the text does not mark either as an exception.
> Proved in [`lean/Hallazgos/A52_ineptitud.lean`](lean/Hallazgos/A52_ineptitud.lean).

Art. 14 (trial period) shows the same pattern, an **unmarked lex specialis**. That makes it a candidate finding
type for the paper.

**Most decisive open terms** (sensitivity ranking, [`objetivos.md`](data/interpretacion/objetivos.md)): dismissal
grounds (arts. 49, 52–55), «otros daños extraordinarios y urgentes» (35.3), «razones objetivas» (34.8),
*cesión ilegal* (43). **27 % of open-term bits never change any result.** The model declared them, but no rule
depends on them.

## λ What the Lean looks like

Each article defines its facts (`Caso`) and one `Bool` per occurrence of an open-textured term (`Lectura`).
Open terms are never resolved. The code quantifies over them, so every claim comes out as
**robust**, **contradictory** or **interpretation-dependent**.

```lean
/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a14.1 «salvo que se justifique en el propio convenio colectivo una duración superior…» -/
  convenioJustifica : Bool
  /-- a14.1 «se reducirá en esta misma proporción»: ¿base = un mes o el límite general? -/
  proporcionSobreUnMes : Bool
  /-- a14.2 «salvo que concurran motivos no relacionados con el embarazo o maternidad». -/
  motivosNoRelacionados : Bool

def normas (L : Lectura) : Normas Caso := [
  { id := "n3", modalidad := .prohibicion,
    texto := "no podrá exceder de seis meses para técnicos y técnicas tituladas",
    supuesto := fun s => s.hayPeriodoPrueba && s.tecnicoTitulado,
    conducta := fun s => s.duracionPrueba > 6 * mes },
  … ]
```

Library design: `Norma σ` carries a deontic modality, a decidable `supuesto` and `conducta`, explicit
`excepcionDe` links with Catala-style default semantics, and an `implicita` flag that counts every exception the
text does not mark. No Mathlib. Money is in cents and durations in days.

## 🚀 Quick start

```bash
uv sync
uv run boe2lean fetch --pdf                 # BOE XML (+ PDF for OCR evals)
uv run boe2lean segment                     # -> data/processed/et_apartados.jsonl
uv run boe2lean extract --model <id> --gold-only
uv run boe2lean eval                        # -> data/reports/extraction-*.md|json
uv run boe2lean formalize --tag <tag>       # -> lean/Gen/<tag>/, data/formal/<tag>.jsonl
uv run boe2lean anomalies --tag <tag>       # conflicts / dilemmas / dead rules
uv run boe2lean ocr-eval --engines textlayer,tesseract,vlm:<id> --sample 20
uv run pytest

cd lean && lake build                       # check the Lean side (toolchain v4.36.0)
```

Models are written as `<provider>:<id>`. Providers: `hf` (Hugging Face router; needs `HF_TOKEN`), `ollama`
(local), `nan`. Defaults: `hf:Qwen/Qwen3.6-35B-A3B` for extraction and `hf:Qwen/Qwen3-VL-8B-Instruct` for OCR,
overridable with `BOE2LEAN_EXTRACT_MODEL`, `BOE2LEAN_EXTRACT_STRONG_MODEL` and `BOE2LEAN_OCR_MODEL`.

<details>
<summary><b>🔭 Tracing with Langfuse</b></summary>

Set `LANGFUSE_PUBLIC_KEY`, `LANGFUSE_SECRET_KEY` and `LANGFUSE_BASE_URL` (e.g. `http://localhost:3000`
self-hosted, `https://cloud.langfuse.com` EU cloud) and every `extract` / `ocr-eval` run is traced. If they are
unset, tracing does nothing. `BOE2LEAN_TRACING=0` disables it explicitly.

- **session** = one run (`extract-<model>[+think|+nothink]-<stamp>`, `ocr-<stamp>`)
- **trace** = one apartado × sample (`extract a14.1`) or one page × engine (`ocr p12 vlm:…`)
- **observations**: `extract` generation (prompt, raw output, tokens, tok/s, reasoning, cache hit), `validate`
  span, `extract.repair1` when a repair was needed
- **scores**: `ungrounded_spans`, `value_wrong`, `duration_cue_recall`, `reference_cue_recall`, `normas`,
  `repairs`, `valid`, and on gold `gold_f1`, `gold_modalidad_acc`, `gold_norma_recall`; OCR: `cer`, `wer`,
  `num_recall`, `missed_paragraphs`. `boe2lean eval` overwrites them (deterministic ids), so metric fixes
  reach old traces.

Useful filters: `ungrounded_spans > 0`, `gold_f1 < 0.6`, level = ERROR, tag `+think` vs `+nothink`.
</details>

## 🗂️ Repository layout

```
boe2lean/
├── src/boe2lean/        # pipeline: boe, segment, rules, extract, formalize, conflicts, sensitivity, ocr, evals
├── lean/
│   ├── LexBOE/          # the hand-designed library (Basico, Analisis)
│   ├── ET/A14.lean      # art. 14 formalized by hand: the worked example
│   ├── Gen/             # LLM-generated articles, one folder per run tag
│   ├── Hallazgos/       # proved findings (e.g. art. 52 conflict)
│   └── Interpretacion/  # case-law layer (e.g. art. 43 cesión ilegal)
├── data/
│   ├── processed/       # segmented apartados + extractions
│   ├── gold/            # silver gold annotations
│   ├── formal/          # per-run formalization / anomaly / sensitivity rows
│   ├── interpretacion/  # open-term ranking + case-law citations
│   └── reports/         # eval reports and run logs
├── docs/                # DESIGN · EVALS · NOTEBOOK
└── tests/               # every metric is itself tested
```

## 🧪 Evaluation principle

**Every metric is itself tested.** Gold must score perfectly, and a known corruption must be caught. A metric
that has never failed on purpose isn't trusted. See [docs/EVALS.md](docs/EVALS.md).

## ⚠️ Known limits

- The model writes its own test cases, so passing tests shows **internal consistency, not fidelity**.
  Independent tests, back-translation and a lawyer sample come next.
- Long articles are under-covered (e.g. art. 51: 27 of 84 normas).
- The anomaly search is random sampling, not exhaustive, and works within a single article only.
- Case-law citations are so far verified only against secondary sources. Only citations and one-line theses
  are stored, never ruling texts (CENDOJ terms).
