"""Evals of the evals: each metric must reward gold and catch a known corruption."""
import copy

import pytest

from boe2lean import evals
from boe2lean.extract import Result
from boe2lean.paths import GOLD, PROCESSED
from boe2lean.schema import Extraccion
from boe2lean.segment import read_jsonl

GOLD_SET = evals.load_gold(GOLD)
APS = {a.id: a for a in read_jsonl(PROCESSED / "et_apartados.jsonl")}


def _res(ex: Extraccion, model="gold", sample=0):
    return Result(ex.apartado_id, model, sample, True, 0, ex.model_dump(), None)


def test_gold_is_fully_grounded():
    for ap, ex in GOLD_SET.items():
        g = evals.grounding(ex, APS[ap].texto)
        assert g["ungrounded"] == 0 and g["near"] == 0, ap


def test_gold_vs_itself_is_perfect():
    rep = evals.evaluate([_res(e) for e in GOLD_SET.values()], APS, GOLD_SET)["gold"]
    assert rep["B_gold"]["micro"]["f1"] == 1.0
    assert rep["B_gold"]["modalidad_acc"] == 1.0
    assert rep["B_gold"]["excepcion_acc"] == 1.0
    assert rep["A_reference_free"]["hallucinated_spans"] == 0
    assert rep["B_gold"]["content"]["f1"] == 1.0


def test_gold_satisfies_cue_detectors():
    """If gold misses a cue, the detector (not the model) is miscalibrated."""
    rep = evals.evaluate([_res(e) for e in GOLD_SET.values()], APS, GOLD_SET)["gold"]["A_reference_free"]
    assert rep["duration_cue_recall"] >= 0.9, rep["raw"]
    assert rep["reference_cue_recall"] >= 0.9, rep["raw"]
    assert rep["value_accuracy"] == 1.0


def test_hallucinated_span_is_caught():
    ex = copy.deepcopy(GOLD_SET["a59.4"])
    ex.normas[0].consecuencia.texto = "caducará a los treinta días naturales"
    assert evals.grounding(ex, APS["a59.4"].texto)["ungrounded"] == 1


def test_wrong_number_is_caught():
    ex = copy.deepcopy(GOLD_SET["a59.4"])
    ex.normas[0].plazos[0].valor = 30
    assert evals.values(ex)["value_wrong"] == 1


def test_wrong_modalidad_and_missing_norma_lower_scores():
    ex = copy.deepcopy(GOLD_SET["a14.1"])
    ex.normas[3].modalidad = "permiso"
    del ex.normas[-1]
    c = evals.compare(ex, GOLD_SET["a14.1"])
    assert c["normas"]["modalidad_ok"] == c["normas"]["aligned"] - 1
    assert c["normas"]["aligned"] == len(GOLD_SET["a14.1"].normas) - 1
    assert c["condicion"]["fn"] >= 2


def test_broken_exception_link_is_caught():
    ex = copy.deepcopy(GOLD_SET["a14.2"])
    ex.normas[3].excepcion_de = None
    c = evals.compare(ex, GOLD_SET["a14.2"])
    assert c["normas"]["excepcion_ok"] == c["normas"]["aligned"] - 1


def test_self_consistency_detects_disagreement():
    a = GOLD_SET["a14.1"]
    b = copy.deepcopy(a)
    b.normas = b.normas[:3]
    assert evals.agreement(a, a) == 1.0
    assert evals.agreement(a, b) < 0.6


@pytest.mark.parametrize("text,expected", [("seis meses", [6.0]), ("veinte días", [20.0]), ("artículo 48.4", [48.4])])
def test_spanish_numbers(text, expected):
    assert evals.numbers_in(text) == expected


def test_span_classes():
    src = evals.norm(APS["a59.4"].texto)
    assert evals.classify_span("caducará a los veinte días", src) == "exact"
    assert evals.classify_span("El ejercicio de la acción ... caducará", src) == "discontinuous"
    assert evals.classify_span("caducará el plazo de la acción", src) == "reconstructed"  # all words in source
    assert evals.classify_span("caducará a los treinta días naturales", src) == "invented"


def test_ellipsis_reconstruction_from_real_run_is_not_invention():
    """Observed on Qwen3.6 (a14.1): it resolved the ellipsis 'ni de dos meses'."""
    src = evals.norm(APS["a14.1"].texto)
    span = "su duración no podrá exceder de dos meses para las demás personas trabajadoras"
    assert evals.classify_span(span, src) == "reconstructed"


def test_content_coverage_ignores_boundary_shift():
    """Observed on Qwen3.6 (a59.4): same words, condición/consecuencia boundary moved."""
    g = GOLD_SET["a59.4"]
    p = copy.deepcopy(g)
    # exactly what the model produced: subject+verb as consecuencia, the term as condición
    p.normas[0].consecuencia.texto = "El ejercicio de la acción contra el despido o resolución de contratos temporales caducará"
    p.normas[0].condiciones[0].texto = "a los veinte días siguientes de aquel en que se hubiera producido"
    c = evals.compare(p, g, APS["a59.4"].texto)
    assert c["content"]["inter"] == c["content"]["gold"]  # all gold content still covered
    assert c["normas"]["aligned"] == len(g.normas)  # alignment survives the shift
    assert c["consecuencia"]["fn"] >= 1  # but the typed atom metric still flags it
