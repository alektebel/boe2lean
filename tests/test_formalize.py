"""formalize.py helpers that don't need Lean or a model."""

from boe2lean import formalize


def test_namespace():
    assert formalize.namespace("a14") == "ET.A14"
    assert formalize.namespace("daoctava") == "ET.Daoctava"


def test_stats_grounding_and_counts():
    src = "1. La duración no podrá exceder de seis meses."
    code = '''structure Lectura where
  justifica : Bool
  deriving Repr
  { id := "1.n1", texto := "no podrá exceder de seis meses", conducta := fun s => s.d > 180 },
  { id := "1.n2", texto := "inventado", conducta := fun _ => true, implicita := true },
example : x = .interpretativo := by decide +kernel'''
    s = formalize.stats(code, src)
    assert (s["normas"], s["textos"], s["textos_literales"]) == (2, 2, 1)
    assert (s["lectura_bits"], s["implicitas"], s["tests"], s["tests_interpretativos"], s["vacuas"]) == (1, 1, 1, 1, 1)


def test_forbidden_ignores_comments():
    code = "-- no axiom here\n/- sorry -/\ndef x := 1"
    assert not formalize.FORBIDDEN.findall(code.split("\n", 2)[2])
    assert formalize.FORBIDDEN.findall("theorem t : False := sorry")


def test_code_extraction():
    assert formalize._code("x\n```lean\nimport LexBOE\n```\n") == "import LexBOE\n"
    assert formalize._code("```lean\nimport LexBOE\ndef a := 1") == "import LexBOE\ndef a := 1"  # cut off
    assert formalize._code("") is None
    assert formalize._code("Let me think about the article…") is None


def test_thresholds_survive_comments():
    from boe2lean import conflicts
    code = "def mes : Nat := 30\n-- comentario\nstructure Caso where\n  n : Nat := 0  -- personas\n  deriving Repr\n" \
           "  supuesto := fun s => 101 ≤ s.n && s.n ≤ 250 && s.d > 6 * mes\n  texto := \"setenta y 75\""
    v = conflicts.thresholds(code)
    assert {100, 101, 102, 249, 250, 251, 180, 181} <= set(v)
    assert 75 not in v  # numbers inside quoted text are not thresholds
