"""Download consolidated legislation from the BOE open-data API.

API docs: https://www.boe.es/datosabiertos/documentos/APIconsolidada.pdf
The consolidated text is served as XML with every historical version of each
block (<bloque>/<version>), which is what lets us pick the text in force at a date.
"""

from pathlib import Path

import httpx

from .paths import RAW

API = "https://www.boe.es/datosabiertos/api/legislacion-consolidada/id/{id}/{part}"
PDF = "https://www.boe.es/buscar/pdf/{year}/{id}-consolidado.pdf"

# Real Decreto Legislativo 2/2015, Estatuto de los Trabajadores (pilot corpus).
ET = "BOE-A-2015-11430"


def _get(url: str, accept: str) -> bytes:
    r = httpx.get(url, headers={"Accept": accept}, timeout=60, follow_redirects=True)
    r.raise_for_status()
    return r.content


def fetch_xml(norma_id: str = ET, force: bool = False) -> Path:
    out = RAW / f"{norma_id}.xml"
    if force or not out.exists():
        out.write_bytes(_get(API.format(id=norma_id, part="texto"), "application/xml"))
    return out


def fetch_pdf(norma_id: str = ET, force: bool = False) -> Path:
    """Consolidated PDF. Used only as OCR input: the XML is the ground truth."""
    out = RAW / f"{norma_id}-consolidado.pdf"
    if force or not out.exists():
        year = norma_id.split("-")[2]
        data = _get(PDF.format(year=year, id=norma_id), "application/pdf")
        if not data.startswith(b"%PDF"):
            raise ValueError(f"{norma_id}: response is not a PDF")
        out.write_bytes(data)
    return out
