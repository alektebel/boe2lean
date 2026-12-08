"""Seed gold set (status: silver, annotated by Claude, pending lawyer review).

Kept as code so every edit is diffable; run to regenerate data/gold/seed_silver.jsonl.
The script refuses to write if any span is not verbatim in the source text.
"""
import json
from boe2lean.evals import grounding
from boe2lean.paths import GOLD, PROCESSED
from boe2lean.schema import Extraccion
from boe2lean.segment import read_jsonl

S = lambda t: {"texto": t}
def P(t, v, u, tipo): return {"texto": t, "valor": v, "unidad": u, "tipo": tipo}
def C(t, v, u, tipo): return {"texto": t, "valor": v, "unidad": u, "tipo": tipo}
def R(t, amb, obj): return {"texto": t, "ambito": amb, "objetivo": obj}
def T(t, motivo): return {"texto": t, "motivo": motivo}
def N(id, mod, cons, dest=None, cond=(), plazos=(), cuantias=(), refs=(), abiertos=(), exc=None):
    return {"id": id, "modalidad": mod, "destinatario": S(dest) if dest else None,
            "condiciones": [S(c) for c in cond], "consecuencia": S(cons), "plazos": list(plazos),
            "cuantias": list(cuantias), "referencias": list(refs), "terminos_abiertos": list(abiertos),
            "excepcion_de": exc}

CONV = "en los términos que, en su caso, se establezcan en los convenios colectivos"
GOLD_SET = {
 "a14.1": [
  N("n1", "permiso", "Podrá concertarse por escrito un periodo de prueba", cond=["por escrito"],
    refs=[R(CONV, "externa", "convenio colectivo")], abiertos=[T(CONV, "remision_convenio")]),
  N("n2", "prohibicion", "su duración no podrá superar los límites máximos previstos en los apartados siguientes",
    refs=[R("los apartados siguientes", "interna", "ET art. 14.1")]),
  N("n3", "permiso", "salvo que se justifique en el propio convenio colectivo una duración superior",
    cond=["por la naturaleza del empleo", "por el interés de la persona trabajadora",
          "por la necesidad de evaluar su idoneidad en caso de suspensión de la relación laboral"],
    refs=[R("el propio convenio colectivo", "externa", "convenio colectivo")],
    abiertos=[T("la naturaleza del empleo", "vaguedad"), T("el interés de la persona trabajadora", "vaguedad"),
              T("la necesidad de evaluar su idoneidad", "vaguedad")], exc="n2"),
  N("n4", "prohibicion", "La duración del periodo de prueba no podrá exceder de seis meses",
    cond=["para técnicos y técnicas tituladas"], plazos=[P("seis meses", 6, "meses", "maximo")]),
  N("n5", "prohibicion", "ni de dos meses", cond=["para las demás personas trabajadoras"],
    plazos=[P("dos meses", 2, "meses", "maximo")]),
  N("n6", "prohibicion", "el periodo de prueba no podrá exceder de tres meses",
    cond=["En las empresas de menos de veinticinco personas trabajadoras", "para las que no sean técnicas tituladas"],
    plazos=[P("tres meses", 3, "meses", "maximo")],
    cuantias=[C("menos de veinticinco personas trabajadoras", 25, "personas", "umbral")], exc="n5"),
  N("n7", "prohibicion", "el periodo de prueba no podrá exceder de un mes",
    cond=["contratos de trabajo de duración determinada que se concierten por un periodo igual o superior a seis meses"],
    plazos=[P("un mes", 1, "meses", "maximo"), P("igual o superior a seis meses", 6, "meses", "minimo")]),
  N("n8", "efecto", "el periodo de prueba se reducirá en esta misma proporción",
    cond=["Para contratos de duración determinada inferiores a seis meses"],
    plazos=[P("inferiores a seis meses", 6, "meses", "maximo")],
    abiertos=[T("en esta misma proporción", "vaguedad")]),
  N("n9", "obligacion", "obligadas a realizar las experiencias que constituyan el objeto de la prueba",
    dest="La empresa y la persona trabajadora"),
  N("n10", "nulidad", "Será nulo el pacto que establezca un periodo de prueba",
    cond=["cuando la persona trabajadora haya ya desempeñado las mismas funciones con anterioridad en la empresa",
          "bajo cualquier modalidad de contratación"], abiertos=[T("las mismas funciones", "vaguedad")]),
 ],
 "a14.2": [
  N("n1", "derecho", "tendrá los derechos y obligaciones correspondientes al puesto de trabajo que desempeñe como si fuera de plantilla",
    dest="la persona trabajadora", cond=["Durante el periodo de prueba"]),
  N("n2", "efecto", "excepto los derivados de la resolución de la relación laboral", exc="n1"),
  N("n3", "permiso", "podrá producirse a instancia de cualquiera de las partes durante su transcurso",
    dest="cualquiera de las partes"),
  N("n4", "nulidad", "La resolución a instancia empresarial será nula", dest="las trabajadoras",
    cond=["por razón de embarazo", "o maternidad"],
    plazos=[P("desde la fecha de inicio del embarazo hasta el comienzo del período de suspensión a que se refiere el artículo 48.4", None, None, "computo")],
    refs=[R("artículo 48.4", "interna", "ET art. 48.4")], exc="n3"),
  N("n5", "efecto", "salvo que concurran motivos no relacionados con el embarazo o maternidad",
    cond=["motivos no relacionados con el embarazo o maternidad"], exc="n4"),
 ],
 "a14.3": [
  N("n1", "efecto", "el contrato producirá plenos efectos",
    cond=["Transcurrido el periodo de prueba sin que se haya producido el desistimiento"]),
  N("n2", "efecto", "computándose el tiempo de los servicios prestados en la antigüedad de la persona trabajadora en la empresa",
    cond=["Transcurrido el periodo de prueba sin que se haya producido el desistimiento"]),
  N("n3", "efecto", "interrumpen el cómputo del mismo",
    cond=["Las situaciones de incapacidad temporal, nacimiento, adopción, guarda con fines de adopción, acogimiento, riesgo durante el embarazo, riesgo durante la lactancia, violencia de género, que afecten a la persona trabajadora durante el periodo de prueba",
          "siempre que se produzca acuerdo entre ambas partes"]),
 ],
 "a59.1": [
  N("n1", "efecto", "prescribirán al año de su terminación",
    cond=["Las acciones derivadas del contrato de trabajo que no tengan señalado plazo especial"],
    plazos=[P("al año de su terminación", 1, "anos", "exacto")]),
  N("n2", "definicion", "se considerará terminado el contrato",
    cond=["El día en que expire el tiempo de duración convenido o fijado por disposición legal o convenio colectivo"],
    refs=[R("disposición legal", "externa", "disposición legal"), R("convenio colectivo", "externa", "convenio colectivo")]),
  N("n3", "definicion", "se considerará terminado el contrato",
    cond=["El día en que termine la prestación de servicios continuados",
          "cuando se haya dado esta continuidad por virtud de prórroga expresa o tácita"]),
 ],
 "a59.2": [
  N("n1", "efecto", "el plazo de un año se computará desde el día en que la acción pudiera ejercitarse",
    cond=["Si la acción se ejercita para exigir percepciones económicas o para el cumplimiento de obligaciones de tracto único",
          "que no puedan tener lugar después de extinguido el contrato"],
    plazos=[P("el plazo de un año", 1, "anos", "exacto")]),
 ],
 "a59.3": [
  N("n1", "efecto", "prescribirán a los tres años contados desde el momento en que cese la situación discriminatoria",
    cond=["Las acciones relativas a la vulneración del derecho a la igualdad y no discriminación en materia retributiva"],
    plazos=[P("a los tres años", 3, "anos", "exacto")]),
 ],
 "a59.4": [
  N("n1", "efecto", "caducará a los veinte días siguientes de aquel en que se hubiera producido",
    cond=["El ejercicio de la acción contra el despido o resolución de contratos temporales"],
    plazos=[P("a los veinte días siguientes", 20, "dias_habiles", "exacto")]),
  N("n2", "definicion", "Los días serán hábiles y el plazo de caducidad a todos los efectos"),
  N("n3", "efecto", "El plazo de caducidad quedará interrumpido",
    cond=["por la presentación de la solicitud de conciliación ante el órgano público de mediación, arbitraje y conciliación competente"]),
 ],
 "a59.5": [
  N("n1", "efecto", "Lo previsto en el apartado anterior será de aplicación",
    cond=["a las acciones contra las decisiones empresariales en materia de movilidad geográfica y modificación sustancial de condiciones de trabajo"],
    refs=[R("el apartado anterior", "interna", "ET art. 59.4")]),
  N("n2", "definicion", "El plazo se computará desde el día siguiente a la fecha de notificación de la decisión empresarial",
    cond=["tras la finalización, en su caso, del periodo de consultas"],
    plazos=[P("desde el día siguiente a la fecha de notificación de la decisión empresarial", None, None, "computo")]),
 ],
}

if __name__ == "__main__":
    src = {a.id: a for a in read_jsonl(PROCESSED / "et_apartados.jsonl")}
    rows, bad = [], []
    for ap_id, normas in GOLD_SET.items():
        ex = Extraccion.model_validate({"apartado_id": ap_id, "normas": normas})
        g = grounding(ex, src[ap_id].texto)
        if g["ungrounded"] or g["near"]:
            bad.append((ap_id, g["ungrounded_examples"], g["near"]))
        rows.append({"apartado_id": ap_id, "status": "silver", "annotator": "claude-opus-5-5",
                     "fecha_vigencia": src[ap_id].fecha_vigencia, "extraccion": ex.model_dump()})
    if bad:
        raise SystemExit(f"ungrounded gold spans: {bad}")
    out = GOLD / "seed_silver.jsonl"
    out.write_text("".join(json.dumps(r, ensure_ascii=False) + "\n" for r in rows))
    n = sum(len(r["extraccion"]["normas"]) for r in rows)
    print(f"{len(rows)} apartados, {n} normas -> {out}")
