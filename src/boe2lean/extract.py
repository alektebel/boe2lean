"""Atom extraction: apartado text -> Extraccion (validated against schema.py).

Scoped task for cheap models: no Lean, no interpretation, only decomposition with
verbatim spans. One repair round-trip is allowed on schema errors; the number of
repairs is recorded because it is itself an eval signal.
"""

import contextvars
import json
from concurrent.futures import ThreadPoolExecutor, as_completed
from dataclasses import dataclass
from pathlib import Path

from pydantic import ValidationError

from datetime import datetime

from . import evals, llm, rules, tracing
from .schema import Estructura, Extraccion
from .segment import Apartado

PROMPT_VERSION = "v2r"  # default (2026-12-05: best on dev); v1, v2 kept for comparison

# v1: the model extracts everything, including plazos/cuantías/referencias.
SYSTEM_V1 = """Eres un analista jurídico que descompone preceptos del derecho laboral español en átomos normativos.
No interpretas ni completas: solo descompones lo que el texto dice.

Reglas:
1. Cada enunciado deóntico o efecto jurídico es una "norma" distinta (una frase puede contener varias).
2. Todo campo "texto" debe ser un fragmento COPIADO LITERALMENTE del apartado (misma ortografía, sin parafrasear,
   sin puntos suspensivos). Usa el fragmento más corto que conserve el sentido.
3. modalidad: obligacion | prohibicion | permiso | derecho | nulidad | definicion | efecto.
   "no podrá exceder" es prohibicion; "será nulo" es nulidad; "prescribirán", "interrumpen", "producirá efectos" es efecto.
4. Si una norma es excepción de otra ("salvo que", "excepto", "no obstante"), crea norma propia con excepcion_de = id de la otra.
5. plazos y cuantias: extrae el valor numérico aunque esté en letra ("seis meses" -> valor 6, unidad "meses").
6. referencias: toda remisión a otro artículo, ley o al convenio colectivo. Normaliza objetivo ("ET art. 48.4").
7. terminos_abiertos: expresiones cuya aplicación exige juicio ("razonable", "justificada", "naturaleza del empleo")
   o remiten la decisión a otro ("en los términos que se establezcan en los convenios colectivos").
8. Responde SOLO con un objeto JSON válido conforme a este esquema:
{schema}"""

# v2: the model extracts structure only; plazos/cuantías/referencias come from rules.py.
# Explicit boundary rules: v1 left the condición/consecuencia boundary to the model, and most
# atom-F1 loss on the dev set was boundary disagreement, not missing content (docs/NOTEBOOK.md).
SYSTEM_V2 = """Eres un analista jurídico que descompone preceptos del derecho laboral español en normas.
No interpretas ni completas: solo descompones lo que el texto dice.

Reglas generales:
1. Cada enunciado deóntico o efecto jurídico es una "norma" distinta (una frase puede contener varias).
2. Todo campo "texto" es un fragmento COPIADO LITERALMENTE del apartado: misma ortografía, sin parafrasear,
   sin puntos suspensivos, sin reconstruir palabras omitidas. Si una norma omite el verbo por elipsis
   ("ni de dos meses"), copia solo el fragmento literal.
3. Los plazos, cuantías y remisiones a otros artículos, leyes o convenios se extraen automáticamente
   fuera de ti: NO los extraigas.

Delimitación (aplícala siempre igual):
4. consecuencia: el fragmento con el verbo normativo (deberá, podrá, no podrá, tendrá derecho, será nulo,
   prescribirán, caducará, se computará, se considerará…) y sus complementos.
   Incluye el sujeto gramatical si el sujeto es lo regulado: "La duración del periodo de prueba no podrá
   exceder de seis meses", "La resolución a instancia empresarial será nula".
5. condiciones: el supuesto de hecho, una entrada por circunstancia.
   - Va aquí el sujeto gramatical cuando delimita a qué casos se aplica la norma:
     "Las acciones derivadas del contrato de trabajo que no tengan señalado plazo especial" (condición)
     + "prescribirán al año de su terminación" (consecuencia).
   - Y cada circunstancia introducida por cuando, si, siempre que, en caso de, para, durante,
     transcurrido, en las empresas de, por razón de…
   - Un supuesto común a varias normas se repite en cada una.
6. destinatario: solo la persona o entidad obligada, facultada o protegida (la empresa, la persona
   trabajadora, los representantes, cualquiera de las partes). Si no aparece en el texto: null.
7. modalidad: obligacion | prohibicion | permiso | derecho | nulidad | definicion | efecto.
   - "no podrá exceder/superar" es prohibicion; "será nulo" es nulidad.
   - "prescribirán", "caducará", "interrumpen", "producirá efectos", "se reducirá" es efecto.
   - "se considerará", "se entenderá", "serán hábiles", "se computará desde" (fija cómo se
     interpreta o calcula algo) es definicion.
8. Excepciones ("salvo que", "excepto", "no obstante"): norma propia con excepcion_de = id de la
   norma excepcionada; su consecuencia empieza en el nexo ("salvo que se justifique…").
9. terminos_abiertos: expresiones cuya aplicación exige juicio ("razonable", "justificada",
   "naturaleza del empleo", "en esta misma proporción") o que remiten la decisión a otro
   ("en los términos que se establezcan en los convenios colectivos"). "hábiles", "naturales" y
   las cifras NO son términos abiertos.
10. Responde SOLO con un objeto JSON válido conforme a este esquema:
{schema}"""

PROMPTS = {"v1": (SYSTEM_V1, Extraccion), "v2": (SYSTEM_V2, Estructura), "v2r": (SYSTEM_V2, Estructura)}
# v2r = v2 with every field required in the decoding schema (empty list / null still allowed).
# Test for: with reasoning on, constrained decoding skipped optional fields (no condiciones at all).
REQUIRE_ALL = {"v2r"}


def decoding_schema(prompt: str) -> dict:
    schema = PROMPTS[prompt][1].model_json_schema()
    if prompt in REQUIRE_ALL:
        for d in [schema, *schema.get("$defs", {}).values()]:
            if "properties" in d:
                d["required"] = list(d["properties"])
    return schema

USER = """apartado_id: {id}
{titulo}

<apartado>
{texto}
</apartado>"""


@dataclass
class Result:
    apartado_id: str
    model: str  # includes the variant, e.g. 'ollama:qwen3.6-35b-a3b+think'
    sample: int
    ok: bool
    repairs: int
    extraccion: dict | None
    error: str | None
    trace_id: str | None = None


def _messages(a: Apartado, prompt: str = PROMPT_VERSION) -> list[dict]:
    system, target = PROMPTS[prompt]
    schema = json.dumps(decoding_schema(prompt), ensure_ascii=False)
    return [
        {"role": "system", "content": system.format(schema=schema)},
        {"role": "user", "content": USER.format(id=a.id, titulo=a.titulo, texto=a.texto)},
    ]


def extract_one(a: Apartado, model: str, sample: int = 0, temperature: float = 0.0, think: bool | None = None,
                prompt: str = PROMPT_VERSION) -> Result:
    base = _messages(a, prompt)
    msgs = base
    target = PROMPTS[prompt][1]
    budget = 16384 if think else 8192  # attempt 0 keeps the original budget, so earlier cached answers stay valid
    err = None
    for attempt in range(3):
        parsed = None
        raw = llm.chat(model, msgs, temperature=temperature, json_mode=True, schema=decoding_schema(prompt), think=think,
                       sample=sample, max_tokens=budget,
                       gen_name="extract" if attempt == 0 else f"extract.repair{attempt}")
        truncated = False
        with tracing.observation("validate", input={"attempt": attempt}) as v:
            try:
                parsed = target.model_validate(llm.parse_json(raw))
                v.update(output={"ok": True, "normas": len(parsed.normas)})
            except (ValidationError, ValueError, json.JSONDecodeError) as e:
                err = str(e)[:2000]
                truncated = isinstance(e, json.JSONDecodeError) or not isinstance(e, ValidationError)
                v.update(output={"ok": False, "truncated": truncated},
                         level="WARNING" if attempt < 2 else "ERROR", status_message=err[:500])
        if parsed is not None:
            if isinstance(parsed, Estructura):
                with tracing.observation("rules.merge") as rm:
                    ex = rules.merge(parsed, a.texto, a.id)
                    rm.update(output={k: sum(len(getattr(n, k)) for n in ex.normas)
                                      for k in ("plazos", "cuantias", "referencias")})
            else:
                ex = parsed
            ex.apartado_id = a.id
            return Result(a.id, model, sample, True, attempt, ex.model_dump(), None)
        # Broken/empty JSON on a long apartado = output cut off (on API models the budget also holds the
        # reasoning): ask again from scratch with 4x budget. Schema errors: send the repair message.
        budget = 32768
        if truncated:
            msgs = base
        else:
            msgs = base + [
                {"role": "assistant", "content": raw},
                {"role": "user", "content": f"El JSON no valida contra el esquema:\n{err}\nDevuelve el JSON corregido completo."},
            ]
    return Result(a.id, model, sample, False, 2, None, err)


def _one_trace(a: Apartado, s: int, model: str, variant: str, temperature: float, think, prompt: str,
               gold: dict) -> tuple[Result, dict]:
    with tracing.observation(
        f"extract {a.id}", as_type="chain", input={"apartado_id": a.id, "titulo": a.titulo, "texto": a.texto},
        metadata={"sample": s, "fecha_vigencia": a.fecha_vigencia, "norma_version": a.norma_version,
                  "in_gold": a.id in gold},
    ) as root:
        try:
            r = extract_one(a, model, s, temperature, think, prompt)
        except Exception as e:  # provider failure after retries: record it, keep the run going
            r = Result(a.id, model, s, False, 0, None, f"{type(e).__name__}: {e}"[:2000])
        r.model = variant  # reasoning on/off and prompt versions are distinct systems in the evals
        r.trace_id = tracing.current_trace_id()
        root.update(output=r.extraccion if r.ok else {"error": r.error}, level=None if r.ok else "ERROR")
        ex = Extraccion.model_validate(r.extraccion) if r.ok else None
        sc = evals.trace_scores(r.trace_id, ex, a.texto, gold.get(a.id), r.repairs, r.error)
    return r, sc


def run(apartados: list[Apartado], model: str, k: int, out: Path, temperature: float,
        think: bool | None = None, gold: dict | None = None, prompt: str = PROMPT_VERSION,
        workers: int = 1) -> list[Result]:
    """k samples per apartado (k>1 needs temperature>0). One Langfuse trace per apartado × sample.
    workers > 1 runs calls in parallel (remote APIs); keep 1 for local Ollama."""
    llm.split(model)  # fail fast (e.g. paid model refused) before any trace or output row
    variant = model if think is None else f"{model}+{'think' if think else 'nothink'}"
    variant = f"{variant}@{prompt}" + (f"@T{temperature:g}" if temperature else "")
    sid = f"extract-{variant}-{datetime.now():%Y%m%d-%H%M%S}"
    gold = gold or {}
    jobs = [(a, s) for a in apartados for s in range(k)]
    results = []
    with out.open("a") as f, tracing.session(
        sid, tags=["extract", variant, prompt],
        metadata={"model": model, "think": think, "temperature": temperature, "k": k, "prompt_version": prompt},
    ), ThreadPoolExecutor(max_workers=workers) as pool:
        # copy_context: each thread inherits the session attributes (contextvars don't cross threads)
        futs = {pool.submit(contextvars.copy_context().run, _one_trace, a, s, model, variant, temperature,
                            think, prompt, gold): (a, s) for a, s in jobs}
        for i, fut in enumerate(as_completed(futs), 1):
            r, sc = fut.result()
            results.append(r)
            f.write(json.dumps(r.__dict__, ensure_ascii=False) + "\n")
            f.flush()
            brief = {k_: round(v_, 3) if isinstance(v_, float) else v_ for k_, v_ in sc.items()
                     if k_ in ("normas", "ungrounded_spans", "gold_f1")}
            print(f"[{i}/{len(jobs)}] {r.apartado_id} [{variant} s{r.sample}] {'ok' if r.ok else 'FAIL'} "
                  f"{brief if r.ok else (r.error or '')[:120]}", flush=True)
    tracing.flush()
    return results


def load(path: Path) -> list[Result]:
    """Last result per (model, apartado, sample): re-runs (often cache hits) must not count as extra samples."""
    latest: dict[tuple, Result] = {}
    for line in path.open():
        if line.strip():
            r = Result(**json.loads(line))
            if "@" not in r.model:  # rows written before prompt versions were part of the system name
                r.model += "@v1"
            latest[(r.model, r.apartado_id, r.sample)] = r
    return list(latest.values())
