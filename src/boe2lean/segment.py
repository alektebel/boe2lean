"""Split a consolidated BOE XML into apartados (the unit of analysis).

Rules (see docs/DESIGN.md):
- only <bloque tipo="precepto">: articles, disposiciones adicionales and finales;
  transitorias (dt*), derogatoria and the approving "artículo único" are excluded;
- the version in force at `as_of` is used (latest fecha_vigencia <= as_of);
- an apartado starts at a paragraph beginning with "N." or "N bis."; following
  paragraphs (letters a), b)…, continuation text) belong to it; an article with no
  numbered paragraphs is one apartado numbered "0";
- <blockquote> amendment notes are kept as metadata, never as normative text.
"""

import json
import re
from dataclasses import asdict, dataclass, field
from datetime import date
from pathlib import Path

from defusedxml import ElementTree as ET

INCLUDE = re.compile(r"^(a\d+|da|df)")
EXCLUDE = re.compile(r"^(dt|dd|aunico)")
NUM = re.compile(r"^(\d+(?:\s+(?:bis|ter|quater))?)\.\s")


@dataclass
class Apartado:
    id: str  # e.g. "a14.1"
    bloque: str  # e.g. "a14"
    numero: str  # "1", "2 bis", "0" for unnumbered
    titulo: str  # "Artículo 14. Periodo de prueba."
    texto: str  # normative text, paragraphs joined by "\n"
    fecha_vigencia: str  # YYYYMMDD of the version used
    norma_version: str  # BOE id of the norm that produced this version
    notas: list[str] = field(default_factory=list)


def _text(el) -> str:
    return re.sub(r"\s+", " ", "".join(el.itertext())).strip()


def _version_at(bloque, as_of: str):
    vs = [v for v in bloque.findall("version") if v.get("fecha_vigencia", "0") <= as_of]
    return vs[-1] if vs else None


def segment(xml_path: Path, as_of: str | None = None) -> list[Apartado]:
    as_of = as_of or date.today().strftime("%Y%m%d")
    root = ET.parse(xml_path).getroot()
    out: list[Apartado] = []
    for b in root.iter("bloque"):
        bid = b.get("id", "")
        if b.get("tipo") != "precepto" or EXCLUDE.match(bid) or not INCLUDE.match(bid):
            continue
        v = _version_at(b, as_of)
        if v is None:
            continue
        titulo, notas, groups = b.get("titulo", bid), [], []
        current: list[str] | None = None
        numero = "0"
        for el in v:
            t = _text(el)
            if not t:
                continue
            if el.tag == "blockquote":
                notas.append(t)
                continue
            cls = el.get("class", "")
            if cls == "articulo":
                titulo = t
                continue
            m = NUM.match(t)
            if m:
                numero = m.group(1)
                current = []
                groups.append((numero, current))
            elif current is None:
                current = []
                groups.append(("0", current))
            current.append(t)
        if not groups:
            continue  # e.g. "(Derogado)" blocks with only a note
        for numero, paras in groups:
            texto = "\n".join(paras)
            if re.fullmatch(r"\(?(Derogad[oa]|Sin contenido)\.?\)?", texto, re.I):
                continue
            out.append(
                Apartado(
                    id=f"{bid}.{numero.replace(' ', '')}",
                    bloque=bid,
                    numero=numero,
                    titulo=titulo,
                    texto=texto,
                    fecha_vigencia=v.get("fecha_vigencia", ""),
                    norma_version=v.get("id_norma", ""),
                    notas=notas,
                )
            )
    return out


def write_jsonl(items: list[Apartado], path: Path) -> None:
    with path.open("w") as f:
        for a in items:
            f.write(json.dumps(asdict(a), ensure_ascii=False) + "\n")


def read_jsonl(path: Path) -> list[Apartado]:
    return [Apartado(**json.loads(l)) for l in path.open() if l.strip()]
