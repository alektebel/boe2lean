"""Step 4: article → Lean, with a compile → repair loop.

For each article, a model writes one Lean file (`ET.A<n>`) on top of the frozen `LexBOE`
library, using the hand-formalized art. 14 as the worked example and the step-2 extraction
as a hint. Lean is the filter: the file must compile with no `sorry`/`axiom`, and its test
cases (`example … := by decide +kernel`) must pass. Compiler errors go back to the model,
up to `MAX_ATTEMPTS` times.

Results go to data/formal/<tag>.jsonl (one row per article) and the final file to
lean/Gen/<tag>/<Name>.lean.
"""

import json
import re
import subprocess
import time
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
from dataclasses import asdict, dataclass, field
from pathlib import Path

from . import extract, llm
from .paths import DATA, PROCESSED, ROOT
from .segment import read_jsonl

LEAN = ROOT / "lean"
LAKE = Path.home() / ".elan/bin/lake"
FORMAL = DATA / "formal"
MAX_ATTEMPTS = 5
HINT_MODEL = "qdiv:unlimited:qwen/qwen3.6-35b@v2r"

FORBIDDEN = re.compile(r"\b(sorry|admit|axiom|native_decide|opaque|unsafe|implemented_by|extern)\b")

SYSTEM = """You formalize articles of the Spanish Estatuto de los Trabajadores (ET) in Lean 4 (core only, no Mathlib, no Batteries), on top of the small library `LexBOE` below. Follow the worked example (art. 14) exactly in style.

Rules:
1. Output ONE Lean file in a single ```lean block. First line `import LexBOE`. Everything inside `namespace {ns}` … `end {ns}`, with `open LexBOE`.
2. `structure Caso` holds the facts of a situation that the article's rules depend on (Bool/Nat fields with defaults, `deriving Repr`). Durations in days (`def mes : Nat := 30` if months appear), money in cents.
3. `structure Lectura` has one Bool per occurrence of an open-textured term (vague or discretionary wording: «causas justificadas», «razonable», «grave», remissions to what a convenio decides…), documented with the verbatim phrase. Never resolve an open term inside a rule; read it from `L`. Also use a Lectura bit when the text is genuinely ambiguous between two readings. Provide `instance : Enumerable Lectura` with nested `[true, false].flatMap … .map` (no `do`; `List` has no Monad instance). If there are no open terms, use `abbrev Lectura := Unit`.
4. `def normas (L : Lectura) : Normas Caso := [ … ]`: one `Norma` per rule in the text, with `id` "<apartado>.n<k>" (e.g. "2.n1"), the right `modalidad`, `destinatario`, `supuesto`, `conducta`, and `texto` = a VERBATIM substring of the article (copy exactly, accents included). Exceptions marked in the text («salvo», «excepto», «sin perjuicio»…) go in `excepcionDe`. If you need an exception the text does not mark (lex specialis), add it with `implicita := true` and a comment.
5. Semantics (from LexBOE): obligacion/derecho are infringed when `supuesto` holds and `conducta` is false; prohibicion when both hold; nulidad/efecto produce effect `id` when both hold; permiso and definicion never infringe. Write `conducta` accordingly (for a limit "no podrá exceder de X", conducta = "exceeds X").
6. References to other articles or laws are not formalized; mention them in a comment, e.g. `-- ref: ET art. 48.4`.
7. At least 3 test cases per apartado as `example : … = .robusto/.contradictorio/.interpretativo := by decide +kernel`, using `veredicto` over all readings, as in the example. Include at least one infringing or effect-producing case, and whenever there is a Lectura bit, one case whose verdict is `.interpretativo`. Every test must be TRUE: compute it by hand before writing it.
8. Forbidden: sorry, admit, axiom, opaque, native_decide, unsafe, partial def, `do` blocks, imports other than LexBOE.
9. If some sentence cannot be expressed in this framework, skip it and say why in a comment starting with `-- NO FORMALIZADO:`.

LexBOE library:
```lean
{lib}
```

Worked example (ET art. 14):
```lean
{example}
```"""

USER = """Formalize this article as namespace `{ns}`.

{titulo}

{texto}

Hint: rules extracted in a previous step (may be incomplete or wrong; the text rules):
{hint}"""


@dataclass
class Row:
    article: str
    model: str
    ok: bool
    attempts: int
    errors: list[str] = field(default_factory=list)
    stats: dict = field(default_factory=dict)
    file: str | None = None
    seconds: float = 0.0


def namespace(bloque: str) -> str:
    return "ET." + bloque[0].upper() + re.sub(r"\W", "_", bloque[1:])


def _hint(aps: list, hints: dict) -> str:
    out = []
    for a in aps:
        ex = hints.get(a.id)
        if not ex:
            continue
        for n in ex["normas"]:
            out.append({
                "apartado": a.numero, "id": n["id"], "modalidad": n["modalidad"],
                "destinatario": (n.get("destinatario") or {}).get("texto"),
                "condiciones": [c["texto"] for c in n.get("condiciones", [])],
                "consecuencia": n["consecuencia"]["texto"],
                "plazos": [p["texto"] for p in n.get("plazos", [])],
                "cuantias": [c["texto"] for c in n.get("cuantias", [])],
                "terminos_abiertos": [t["texto"] for t in n.get("terminos_abiertos", [])],
                "excepcion_de": n.get("excepcion_de"),
            })
    return "\n".join(json.dumps(o, ensure_ascii=False) for o in out) or "(none)"


def _code(text: str) -> str | None:
    """The Lean file in the answer; None if there is none (e.g. reasoning used the whole budget)."""
    m = re.findall(r"```(?:lean4?|)[ \t]*\n(.*?)```", text, re.S)
    if m:
        return max(m, key=len)
    m = re.search(r"```(?:lean4?|)[ \t]*\n(.*)", text, re.S)  # unclosed fence: answer cut off
    if m:
        return m.group(1)
    return text if "import LexBOE" in text else None


def _norm(s: str) -> str:
    return re.sub(r"\s+", " ", s).strip()


def stats(code: str, source: str) -> dict:
    textos = re.findall(r'texto\s*:=\s*"((?:[^"\\]|\\.)*)"', code)
    src = _norm(source)
    grounded = sum(_norm(t.replace('\\"', '"')) in src for t in textos)
    lectura = re.search(r"structure Lectura where(.*?)(?:deriving|\n\n|instance)", code, re.S)
    return {
        "normas": len(re.findall(r'\bid\s*:=\s*"', code)),
        "textos": len(textos),
        "textos_literales": grounded,
        "lectura_bits": len(re.findall(r"^\s+\w+\s*:\s*Bool", lectura.group(1), re.M)) if lectura else 0,
        "implicitas": len(re.findall(r"implicita\s*:=\s*true", code)),
        "tests": len(re.findall(r"^example\b", code, re.M)),
        "tests_interpretativos": len(re.findall(r"\.interpretativo\s*:=", code)),
        # rules whose conducta is constant: they compile but say nothing checkable
        "vacuas": len(re.findall(r"conducta\s*:=\s*fun\s+_\s*=>\s*(?:true|false)\b", code)),
        "no_formalizado": len(re.findall(r"--\s*NO FORMALIZADO", code)),
        "refs": len(re.findall(r"--\s*ref:", code)),
    }


def check(code: str, path: Path, ns: str) -> str | None:
    """None if the file is accepted, else the error text to send back."""
    bad = sorted(set(FORBIDDEN.findall(re.sub(r"--.*|/-.*?-/", "", code, flags=re.S))))
    problems = []
    if bad:
        problems.append(f"Forbidden constructs: {', '.join(bad)}.")
    if f"namespace {ns}" not in code:
        problems.append(f"The file must use `namespace {ns}`.")
    if not re.search(r"^example\b", code, re.M):
        problems.append("No test cases (`example … := by decide +kernel`).")
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(code)
    try:
        p = subprocess.run([str(LAKE), "env", "lean", str(path)], cwd=LEAN, capture_output=True, text=True,
                           timeout=600)
        out = (p.stdout + p.stderr).replace(str(path), path.name)
        if p.returncode != 0 or "error" in out:
            problems.append(out.strip())
    except subprocess.TimeoutExpired:
        problems.append("Lean timed out (600 s): simplify the test cases.")
    return "\n".join(problems)[:8000] or None


def formalize_article(bloque: str, aps: list, model: str, tag: str, hints: dict, system: str) -> Row:
    t0 = time.time()
    ns = namespace(bloque)
    source = "\n\n".join(a.texto for a in aps)
    path = LEAN / "Gen" / tag / f"{ns.split('.')[1]}.lean"
    msgs = [
        {"role": "system", "content": system.replace("{ns}", ns)},
        {"role": "user", "content": USER.format(ns=ns, titulo=aps[0].titulo, texto=source, hint=_hint(aps, hints))},
    ]
    row = Row(bloque, model, False, 0, file=str(path.relative_to(ROOT)))
    # After an empty answer (reasoning used the whole budget) retry with double the budget and a
    # new sample index, so the retry is a fresh request and not the cached empty answer.
    # (enable_thinking=false is not honoured by the API on long prompts, so it is not used.)
    budget, sample = 32768, 0
    for attempt in range(MAX_ATTEMPTS):
        row.attempts = attempt + 1
        try:
            text = llm.chat(model, msgs, max_tokens=budget, sample=sample, gen_name=f"formalize.{bloque}.{attempt}")
        except Exception as e:  # provider failure: record and stop
            row.errors.append(f"provider: {e}")
            break
        code = _code(text)
        if code is None:
            # Reasoning ate the whole budget and no file came out: ask again without reasoning.
            row.errors.append("empty answer (no Lean code)")
            row.stats["respuestas_vacias"] = row.stats.get("respuestas_vacias", 0) + 1
            budget, sample = 65536, attempt + 1
            continue
        err = check(code, path, ns)
        row.stats = stats(code, source) | {k: v for k, v in row.stats.items() if k == "respuestas_vacias"}
        row.stats["presupuesto"] = budget
        if err is None:
            row.ok = True
            break
        row.errors.append(err[:2000])
        msgs += [{"role": "assistant", "content": f"```lean\n{code}\n```"},
                 {"role": "user", "content": f"Lean rejected the file:\n\n{err}\n\nFix it and output the whole corrected file."}]
    row.seconds = round(time.time() - t0, 1)
    return row


def failed(tag: str) -> list[str]:
    """Articles whose last row in data/formal/<tag>.jsonl did not compile."""
    last = {}
    for line in (FORMAL / f"{tag}.jsonl").open():
        r = json.loads(line)
        last[r["article"]] = r["ok"]
    return [a for a, ok in last.items() if not ok]


def run(articles: list[str] | None, model: str, tag: str | None = None, workers: int = 2) -> list[Row]:
    llm.split(model)  # fail fast on paid models
    tag = tag or re.sub(r"\W+", "_", model.split(":")[-1])
    by_art = defaultdict(list)
    for a in read_jsonl(PROCESSED / "et_apartados.jsonl"):
        by_art[a.bloque].append(a)
    todo = articles or list(by_art)
    hints = {r.apartado_id: r.extraccion for r in extract.load(PROCESSED / "extractions.jsonl")
             if r.model == HINT_MODEL and r.ok and r.sample == 0}
    system = (SYSTEM.replace("{lib}", (LEAN / "LexBOE/Basico.lean").read_text())
              .replace("{example}", (LEAN / "ET/A14.lean").read_text()))
    out = FORMAL / f"{tag}.jsonl"
    out.parent.mkdir(parents=True, exist_ok=True)
    rows = []

    def one(art):
        r = formalize_article(art, by_art[art], model, tag, hints, system)
        with out.open("a") as f:
            f.write(json.dumps(asdict(r), ensure_ascii=False) + "\n")
        s = r.stats
        print(f"[{art}] {'OK ' if r.ok else 'FAIL'} attempts={r.attempts} normas={s.get('normas')} "
              f"tests={s.get('tests')} lectura={s.get('lectura_bits')} literal={s.get('textos_literales')}/"
              f"{s.get('textos')} {r.seconds}s", flush=True)
        return r

    with ThreadPoolExecutor(workers) as ex:
        rows = list(ex.map(one, todo))
    return rows
