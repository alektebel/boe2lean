"""Deterministic extraction of plazos, cuantías and referencias (no model).

These atoms have a fixed surface form ("seis meses", "diez por ciento", "artículo 48.4",
"Ley 36/2011", "convenio colectivo"), so regular expressions get them right and fast. The model
(prompt v2) is only asked for structure; `merge` attaches these atoms to its normas by position.

Two roles:
- component of the hybrid pipeline (extract.py, prompt v2)
- baseline for the paper: "rules alone reach X on these atom types; the LLM adds Y on structure"
"""

import re
from dataclasses import dataclass

from .schema import Cuantia, Estructura, Extraccion, Norma, Plazo, Referencia

# ---------------------------------------------------------------- Spanish numbers

_UNITS = {
    "un": 1, "uno": 1, "una": 1, "dos": 2, "tres": 3, "cuatro": 4, "cinco": 5, "seis": 6, "siete": 7, "ocho": 8,
    "nueve": 9, "diez": 10, "once": 11, "doce": 12, "trece": 13, "catorce": 14, "quince": 15, "dieciséis": 16,
    "diecisiete": 17, "dieciocho": 18, "diecinueve": 19, "veinte": 20, "veintiún": 21, "veintiuno": 21,
    "veintiuna": 21, "veintidós": 22, "veintitrés": 23, "veinticuatro": 24, "veinticinco": 25, "veintiséis": 26,
    "veintisiete": 27, "veintiocho": 28, "veintinueve": 29, "treinta": 30, "cuarenta": 40, "cincuenta": 50,
    "sesenta": 60, "setenta": 70, "ochenta": 80, "noventa": 90, "cien": 100, "ciento": 100,
    "doscientos": 200, "doscientas": 200, "trescientos": 300, "trescientas": 300, "cuatrocientos": 400,
    "quinientos": 500, "seiscientos": 600, "setecientos": 700, "ochocientos": 800, "novecientos": 900,
    "mil": 1000,
}
_W = "|".join(sorted(map(re.escape, _UNITS), key=len, reverse=True))
NUM = rf"(?:\d+(?:[.,]\d+)?|(?:{_W})(?:\s+(?:y\s+)?(?:{_W}))*)"


def parse_number(s: str) -> float | None:
    s = s.strip().lower()
    if s[0].isdigit():
        return float(s.replace(".", "").replace(",", ".")) if re.fullmatch(r"\d{1,3}(\.\d{3})+", s) \
            else float(s.replace(",", "."))
    total = cur = 0
    for w in s.split():
        if w == "y":
            continue
        if w not in _UNITS:
            return None
        if w == "mil":
            total += max(cur, 1) * 1000
            cur = 0
        else:
            cur += _UNITS[w]
    return float(total + cur)


# ---------------------------------------------------------------- patterns

_QUAL = (r"(?:(?:igual\s+o\s+)?(?:superior|inferior)(?:es)?\s+a|no\s+(?:superior|inferior)(?:es)?\s+a|"
         r"más\s+de|menos\s+de|al\s+menos|hasta|un\s+(?:máximo|mínimo)\s+de(?:l)?|"
         r"(?:un|el)\s+plazo\s+(?:máximo\s+|mínimo\s+)?de|a\s+los|a\s+las|al)\s+")
_TIME = r"(?:días?|semanas?|mes(?:es)?|años?|horas?)"
_QTY = (r"(?:por\s+ciento|%|euros|personas\s+trabajadoras|trabajador(?:es|as)?|personas|miembros|"
        r"mensualidades|días\s+de\s+salario|días\s+por\s+año)")

QUANTITY = re.compile(
    rf"(?<!\w)(?P<qual>{_QUAL})?(?P<num>{NUM})\s+(?P<unit>{_QTY}|{_TIME}(?:\s+(?P<adj>hábiles|naturales))?)"
    rf"(?P<tail>\s+siguientes)?(?!\w)",
    re.I,
)
AL_ANO = re.compile(r"(?<!\w)al año(?!\w)", re.I)

_ART = r"\d+(?:\s+(?:bis|ter|quater))?(?:\.\d+)?(?:\.?\s*[a-z]\))?"
_LAW = (r"(?:Ley\s+Orgánica|Ley|Real\s+Decreto(?:-ley|\s+Legislativo)?)\s+\d+/\d{4}"
        r"(?:,\s+de\s+\d+\s+de\s+[a-záéíóú]+)?|"
        r"Ley\s+General\s+de\s+la\s+Seguridad\s+Social|Ley\s+sobre\s+Infracciones\s+y\s+Sanciones\s+en\s+el\s+Orden\s+Social|"
        r"Ley\s+Reguladora\s+de\s+la\s+Jurisdicción\s+Social|Ley\s+de\s+Prevención\s+de\s+Riesgos\s+Laborales|"
        r"Ley\s+Concursal|Estatuto\s+Básico\s+del\s+Empleado\s+Público")
REFS = [
    ("article", re.compile(
        rf"(?<!\w)artículos?\s+(?P<art>{_ART}(?:(?:,\s*|\s+y\s+){_ART})*)"
        rf"(?:\s+(?:de\s+(?:la|esta)|del)\s+(?P<law>{_LAW}|presente\s+ley|esta\s+ley))?", re.I)),
    ("law", re.compile(rf"(?<!\w)(?P<law>{_LAW})", re.I)),
    ("relative", re.compile(
        r"(?<!\w)(?:(?:el|los|del|al|en\s+el|en\s+los)\s+)?(?:(?P<kind>apartados?|párrafos?|letras?)\s+"
        r"(?P<rel>anterior(?:es)?|siguientes?|precedentes?|\d+(?:\s+y\s+\d+)?|[a-z]\)(?:\s+y\s+[a-z]\))?)|"
        r"(?P<kind2>artículo)\s+(?P<rel2>anterior|siguiente))", re.I)),
    ("convenio", re.compile(
        r"(?<!\w)(?:(?:el|los|un|del|al|por|en|mediante|de)\s+(?:(?:el|los|un)\s+)?)?(?:propio\s+)?"
        r"convenios?\s+colectivos?(?:\s+de\s+(?:ámbito\s+)?(?:sectorial|empresa|aplicación))?", re.I)),
    ("legal", re.compile(r"(?<!\w)disposici(?:ón|ones)\s+legal(?:es)?(?!\w)", re.I)),
]


@dataclass
class Atom:
    kind: str  # plazo | cuantia | referencia
    start: int
    end: int
    obj: Plazo | Cuantia | Referencia


def _left(src: str, start: int, n: int = 70) -> str:
    """Left context inside the same sentence."""
    ctx = src[max(0, start - n):start]
    return re.split(r"[.;:]\s", ctx)[-1].lower()


def _tipo(qual: str, left: str) -> str:
    """The qualifier glued to the number decides; otherwise the left context of the sentence."""
    q = qual.lower()
    if q and not q.startswith(("a los", "a las", "al ", "el plazo", "un plazo")):
        return _tipo_ctx(q)
    return _tipo_ctx(f"{left} {q}")


def _tipo_ctx(c: str) -> str:
    if re.search(r"igual\s+o\s+superior|no\s+inferior|mínim[oa]|al\s+menos|más\s+de", c):
        return "minimo"
    if re.search(r"no\s+podrá\s+(?:exceder|superar)|máxim[oa]|inferior|hasta|menos\s+de|no\s+superior|\bni\s+de\b", c):
        return "maximo"
    return "exacto"


def _quantity_unit(unit: str) -> tuple[str, str]:
    u = unit.lower()
    if u.startswith("por ciento") or u == "%":
        return "cuantia", "porcentaje"
    if u == "euros":
        return "cuantia", "euros"
    if u.startswith(("persona", "trabajador", "miembro")):
        return "cuantia", "personas"
    if u == "mensualidades":
        return "cuantia", "mensualidades"
    if u.startswith("días de salario") or u.startswith("días por año"):
        return "cuantia", "dias_salario"
    if u.startswith("día"):
        return "plazo", "dias_habiles" if "hábiles" in u else "dias"
    if u.startswith("semana"):
        return "plazo", "semanas"
    if u.startswith("mes"):
        return "plazo", "meses"
    if u.startswith("año"):
        return "plazo", "anos"
    return "plazo", "horas"


def _norm_art(art: str) -> str:
    return re.sub(r"\s+", " ", art.strip())


def _apartado_parts(apartado_id: str) -> tuple[str, int | None]:
    """'a14.1' -> ('14', 1); 'a48bis.2' -> ('48bis', 2); 'da1' -> ('da1', None)."""
    m = re.fullmatch(r"a(\w+?)\.(\d+)", apartado_id)
    if m:
        return m.group(1), int(m.group(2))
    return apartado_id, None


def _reference(kind: str, m: re.Match, apartado_id: str) -> Referencia:
    art, num = _apartado_parts(apartado_id)
    text = m.group(0)
    if kind == "article":
        law = (m.group("law") or "")
        target = _norm_art(m.group("art"))
        if law and not re.match(r"(presente|esta)\s+ley", law, re.I):
            short = "LGSS" if "Seguridad Social" in law else re.sub(r",\s+de\s+.*", "", law)
            return Referencia(texto=text, ambito="externa", objetivo=f"{short} art. {target}")
        return Referencia(texto=text, ambito="interna", objetivo=f"ET art. {target}")
    if kind == "law":
        law = m.group("law")
        short = "LGSS" if "Seguridad Social" in law else re.sub(r",\s+de\s+.*", "", law)
        return Referencia(texto=text, ambito="externa", objetivo=short)
    if kind == "convenio":
        return Referencia(texto=text, ambito="externa", objetivo="convenio colectivo")
    if kind == "legal":
        return Referencia(texto=text, ambito="externa", objetivo="disposición legal")
    # relative
    rel = (m.group("rel") or m.group("rel2")).lower()
    what = (m.group("kind") or m.group("kind2")).lower()
    if what.startswith("apartado") and rel[0].isdigit():
        return Referencia(texto=text, ambito="interna", objetivo=f"ET art. {art}.{rel.split()[0]}")
    if what.startswith("apartado") and rel.startswith("anterior") and num and num > 1 and rel == "anterior":
        return Referencia(texto=text, ambito="interna", objetivo=f"ET art. {art}.{num - 1}")
    if what == "artículo" and rel == "anterior" and art.isdigit():
        return Referencia(texto=text, ambito="interna", objetivo=f"ET art. {int(art) - 1}")
    return Referencia(texto=text, ambito="interna", objetivo=f"ET art. {art}")


def _drop_overlaps(atoms: list[Atom]) -> list[Atom]:
    """Within a kind, keep the longest of overlapping matches ('artículo 139 de la Ley 36/2011' beats 'Ley 36/2011')."""
    out: list[Atom] = []
    for a in sorted(atoms, key=lambda a: (a.start, -(a.end - a.start))):
        if out and out[-1].kind == a.kind and a.start < out[-1].end:
            if a.end - a.start > out[-1].end - out[-1].start:
                out[-1] = a
            continue
        out.append(a)
    return out


def extract(source: str, apartado_id: str = "") -> list[Atom]:
    atoms: list[Atom] = []
    for m in QUANTITY.finditer(source):
        val = parse_number(m.group("num"))
        kind, unit = _quantity_unit(m.group("unit"))
        if unit == "personas" and m.group("num").lower() in ("un", "una", "uno"):
            continue  # "un trabajador" is an article, not a quantity
        qual = m.group("qual") or ""
        tipo = _tipo(qual, _left(source, m.start()))
        if kind == "plazo":
            obj = Plazo(texto=m.group(0), valor=val, unidad=unit, tipo=tipo)
        else:
            obj = Cuantia(texto=m.group(0), valor=val, unidad=unit, tipo="umbral" if unit == "personas" else tipo)
        atoms.append(Atom(kind, m.start(), m.end(), obj))
    for m in AL_ANO.finditer(source):
        if not any(a.start <= m.start() < a.end for a in atoms):
            atoms.append(Atom("plazo", m.start(), m.end(), Plazo(texto=m.group(0), valor=1, unidad="anos", tipo="exacto")))
    refs = [Atom("referencia", m.start(), m.end(), _reference(kind, m, apartado_id))
            for kind, rx in REFS for m in rx.finditer(source)]
    return _drop_overlaps(atoms) + _drop_overlaps(refs)


def as_extraccion(source: str, apartado_id: str) -> Extraccion:
    """Rules-only output, in the extraction schema (one placeholder norma holding every atom)."""
    atoms = extract(source, apartado_id)
    n = Norma(id="n1", modalidad="efecto", consecuencia={"texto": ""},
              plazos=[a.obj for a in atoms if a.kind == "plazo"],
              cuantias=[a.obj for a in atoms if a.kind == "cuantia"],
              referencias=[a.obj for a in atoms if a.kind == "referencia"])
    return Extraccion(apartado_id=apartado_id, normas=[n])


# ---------------------------------------------------------------- merge with model structure


def _intervals(n, source: str) -> list[tuple[int, int]]:
    spans = [n.consecuencia, *n.condiciones] + ([n.destinatario] if n.destinatario else [])
    out = []
    for s in spans:
        i = source.find(s.texto) if s.texto else -1
        if i >= 0:
            out.append((i, i + len(s.texto)))
    return out


def merge(est: Estructura, source: str, apartado_id: str) -> Extraccion:
    """Attach each rule atom to the norma whose spans contain it (else the nearest one).
    A shared condition makes several normas contain the atom: it goes to the first, which is enough
    for span-level evals; the Lean step re-reads the text anyway."""
    normas = [Norma(**n.model_dump()) for n in est.normas]
    if not normas:
        return Extraccion(apartado_id=apartado_id, normas=[])
    ivs = [_intervals(n, source) for n in est.normas]
    for a in extract(source, apartado_id):
        def dist(k):
            if not ivs[k]:
                return 10**9
            return min(0 if s <= a.start < e or s < a.end <= e else min(abs(a.start - e), abs(s - a.end))
                       for s, e in ivs[k])
        target = normas[min(range(len(normas)), key=dist)]
        {"plazo": target.plazos, "cuantia": target.cuantias, "referencia": target.referencias}[a.kind].append(a.obj)
    return Extraccion(apartado_id=apartado_id, normas=normas)
