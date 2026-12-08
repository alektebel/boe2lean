"""Legal-atom schema: the extraction target and the anchor for the coverage metric.

Each apartado is decomposed into normas. Every leaf is a `Span` whose `texto` must
be a verbatim substring of the apartado. That is what makes extraction checkable
without gold: an ungrounded span is a hallucination by construction.

The structure mirrors the planned Lean deep embedding (`LexBOE.Norma`), so a
norma here maps 1:1 to a constructor application there.
"""

from typing import Literal

from pydantic import BaseModel, Field

Modalidad = Literal[
    "obligacion",  # deberá, está obligado a
    "prohibicion",  # no podrá, queda prohibido
    "permiso",  # podrá
    "derecho",  # tendrá derecho a
    "nulidad",  # será nulo
    "definicion",  # se entiende por, se considerará
    "efecto",  # producirá efectos, interrumpe, prescribirá (consecuencia jurídica automática)
]


class Span(BaseModel):
    texto: str = Field(description="Fragmento copiado literalmente del apartado.")


class Plazo(Span):
    valor: float | None = Field(None, description="Número; null si no es numérico.")
    unidad: Literal["dias", "dias_habiles", "semanas", "meses", "anos", "horas", "otro"] | None = None
    tipo: Literal["maximo", "minimo", "exacto", "computo"] | None = None


class Cuantia(Span):
    valor: float | None = None
    unidad: str | None = Field(None, description="euros, dias_salario, porcentaje, personas, horas…")
    tipo: Literal["maximo", "minimo", "exacto", "umbral"] | None = None


class Referencia(Span):
    ambito: Literal["interna", "externa"] = Field(
        description="interna = al propio Estatuto; externa = otra norma o a convenio colectivo."
    )
    objetivo: str = Field(description="Normalizado: 'ET art. 48.4', 'LGSS art. 205', 'convenio colectivo'.")


class TerminoAbierto(Span):
    motivo: Literal["vaguedad", "discrecionalidad", "remision_convenio", "otro"]


class Norma(BaseModel):
    id: str = Field(description="n1, n2, … único dentro del apartado.")
    modalidad: Modalidad
    destinatario: Span | None = Field(None, description="A quién obliga/faculta/protege.")
    condiciones: list[Span] = Field(default_factory=list, description="Supuestos de hecho.")
    consecuencia: Span = Field(description="La conducta o efecto jurídico.")
    plazos: list[Plazo] = Field(default_factory=list)
    cuantias: list[Cuantia] = Field(default_factory=list)
    referencias: list[Referencia] = Field(default_factory=list)
    terminos_abiertos: list[TerminoAbierto] = Field(default_factory=list)
    excepcion_de: str | None = Field(None, description="id de la norma que esta excepciona, si la hay.")


class Extraccion(BaseModel):
    apartado_id: str
    normas: list[Norma]


class NormaEstructura(BaseModel):
    """Prompt v2: the model returns only structure; plazos/cuantías/referencias come from rules.py."""
    id: str = Field(description="n1, n2, … único dentro del apartado.")
    modalidad: Modalidad
    destinatario: Span | None = Field(None, description="Persona o entidad obligada, facultada o protegida.")
    condiciones: list[Span] = Field(default_factory=list, description="Supuestos de hecho.")
    consecuencia: Span = Field(description="Frase con el verbo normativo y sus complementos.")
    terminos_abiertos: list[TerminoAbierto] = Field(default_factory=list)
    excepcion_de: str | None = Field(None, description="id de la norma que esta excepciona, si la hay.")


class Estructura(BaseModel):
    apartado_id: str
    normas: list[NormaEstructura]


ATOM_FIELDS = {
    "destinatario": "destinatario",
    "condicion": "condiciones",
    "consecuencia": "consecuencia",
    "plazo": "plazos",
    "cuantia": "cuantias",
    "referencia": "referencias",
    "termino_abierto": "terminos_abiertos",
}


def atoms(ex: Extraccion) -> list[tuple[str, str, str]]:
    """Flatten to (norma_id, atom_type, span_text) for span-level evaluation."""
    out = []
    for n in ex.normas:
        for kind, attr in ATOM_FIELDS.items():
            v = getattr(n, attr)
            for s in v if isinstance(v, list) else [v] if v else []:
                out.append((n.id, kind, s.texto))
    return out
