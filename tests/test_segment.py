from boe2lean.paths import PROCESSED
from boe2lean.segment import read_jsonl

APS = {a.id: a for a in read_jsonl(PROCESSED / "et_apartados.jsonl")}


def test_known_apartados_present():
    for i in ("a14.1", "a14.2", "a14.3", "a59.4", "a37.3", "a56.1"):
        assert i in APS, i


def test_transitorias_excluded_and_numbering():
    assert not any(a.bloque.startswith("dt") for a in APS.values())
    assert APS["a14.2"].texto.startswith("2. ")
    assert "Se modifica" not in APS["a14.1"].texto  # amendment notes are metadata only
