"""rules.py: number parsing, atom extraction, merge with model structure, and baseline vs gold."""

from boe2lean import evals, rules
from boe2lean.paths import GOLD, PROCESSED
from boe2lean.schema import Estructura
from boe2lean.segment import read_jsonl

APS = {a.id: a for a in read_jsonl(PROCESSED / "et_apartados.jsonl")}
GOLD_SET = evals.load_gold(GOLD)


def one(text, ap="a14.2"):
    return [(a.kind, a.obj) for a in rules.extract(text, ap)]


def test_spanish_numbers():
    cases = {"seis": 6, "veinticinco": 25, "setenta y cinco": 75, "ciento veinte": 120,
             "doscientos cincuenta": 250, "dos mil": 2000, "48": 48, "1.000": 1000, "2,5": 2.5}
    for s, v in cases.items():
        assert rules.parse_number(s) == v, s


def test_plazo_type_from_qualifier_and_context():
    (_, p), = one("La duración no podrá exceder de seis meses")
    assert (p.texto, p.valor, p.unidad, p.tipo) == ("seis meses", 6, "meses", "maximo")
    (_, p), = one("por un periodo igual o superior a seis meses")
    assert p.tipo == "minimo"
    (_, p), = one("hasta catorce días con un mínimo de")  # the qualifier glued to the number wins
    assert p.tipo == "maximo"
    (_, p), = one("en el plazo de diez días hábiles")
    assert p.unidad == "dias_habiles" and p.valor == 10


def test_cuantias_and_indefinite_article():
    (k, c), = one("doscientos cincuenta trabajadores")
    assert k == "cuantia" and c.valor == 250 and c.unidad == "personas" and c.tipo == "umbral"
    (k, c), = one("el setenta y cinco por ciento")
    assert k == "cuantia" and c.valor == 75 and c.unidad == "porcentaje"
    assert one("un trabajador") == []  # article, not a quantity


def test_references():
    (k, r), = one("artículo 139 de la Ley 36/2011, de 10 de octubre")  # one ref, not article + law
    assert r.ambito == "externa" and r.objetivo == "Ley 36/2011 art. 139"
    (_, r), = one("a que se refiere el artículo 48.4")
    assert (r.ambito, r.objetivo) == ("interna", "ET art. 48.4")
    (_, r), = one("Lo previsto en el apartado anterior", "a59.5")
    assert r.objetivo == "ET art. 59.4"
    (_, r), = one("en el artículo 83")  # not caught by the relative pattern
    assert r.objetivo == "ET art. 83"
    (_, r), = one("los convenios colectivos")
    assert r.objetivo == "convenio colectivo" and r.ambito == "externa"


def test_rule_spans_are_verbatim_everywhere():
    for a in APS.values():
        for atom in rules.extract(a.texto, a.id):
            assert a.texto[atom.start:atom.end] == atom.obj.texto


def test_baseline_against_gold():
    """Regression floor for the rules-only baseline on the dev gold (8 apartados)."""
    rep = evals.rules_report(APS, GOLD_SET)
    assert rep["surface"]["f1"] >= 0.85
    assert rep["value_accuracy"] == 1.0


def test_merge_attaches_by_position():
    src = APS["a14.1"].texto
    est = Estructura.model_validate({"apartado_id": "a14.1", "normas": [
        {"id": "n1", "modalidad": "prohibicion",
         "consecuencia": {"texto": "La duración del periodo de prueba no podrá exceder de seis meses"}},
        {"id": "n2", "modalidad": "prohibicion", "consecuencia": {"texto": "el periodo de prueba no podrá exceder de tres meses"}},
    ]})
    ex = rules.merge(est, src, "a14.1")
    assert [p.texto for p in ex.normas[0].plazos][:1] == ["seis meses"]
    assert "tres meses" in [p.texto for p in ex.normas[1].plazos]
    n_rules = len(rules.extract(src, "a14.1"))
    assert sum(len(n.plazos) + len(n.cuantias) + len(n.referencias) for n in ex.normas) == n_rules
