import LexBOE
/-!
# ET art. 72 — Representantes de quienes presten servicios en trabajos fijos-discontinuos
y de trabajadores no fijos.

Modelado:
* Duraciones en días; «un año» = 365 días (aproximación del formalizador).
* El artículo no contiene términos abiertos ni ambigüedades genuinas: las categorías
  («trabajos fijos-discontinuos», «contrato de duración determinada», «trabajadores fijos
  de plantilla») son categorías legales definidas fuera del artículo, y los umbrales
  («superior a un año», «hasta un año», «doscientos días») son exactos. Por eso
  `Lectura := Unit`.
* Las reglas del apartado 2 son ficciones legales de cómputo («se computarán como»),
  modalidad `definicion`: nunca infringen; sólo se comprueba si aplican.
* El «Por tanto, a efectos de determinar el número de representantes, se estará a lo
  siguiente» del encabezamiento del 2 es un conector, no una norma.
-- ref: ET art. 42 (trabajos fijos-discontinuos)
-- ref: ET art. 8 (contrato de duración determinada)
-- ref: ET Título III (órganos de representación)
-/

namespace ET.A72
open LexBOE

def anio : Nat := 365

/-- Hechos de una situación de cómputo de representantes. -/
structure Caso where
  /-- Presta servicios en trabajos fijos-discontinuos. -/
  fijoDiscontinuo : Bool := false
  /-- Vinculado por contrato de duración determinada. -/
  contratoDeterminado : Bool := false
  /-- Duración del contrato, en días. -/
  duracionContrato : Nat := 0
  /-- Días trabajados en el periodo de un año anterior a la convocatoria. -/
  diasTrabajados : Nat := 0
  /-- Está representado por los órganos del título. -/
  representado : Bool := false
  deriving Repr

abbrev Lectura := Unit

def normas (_ : Lectura) : Normas Caso := [
  -- a72.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "los órganos que se establecen en este título",
    texto := "estarán representados por los órganos que se establecen en este título conjuntamente con los trabajadores fijos de plantilla",
    supuesto := fun s => s.fijoDiscontinuo || s.contratoDeterminado,
    conducta := fun s => s.representado },
  -- a72.2.a)
  { id := "2.n1", modalidad := .definicion,
    texto := "se computarán como trabajadores fijos de plantilla",
    supuesto := fun s => s.fijoDiscontinuo || (s.contratoDeterminado && s.duracionContrato > anio),
    conducta := fun _ => true },
  -- a72.2.b)
  { id := "2.n2", modalidad := .definicion,
    texto := "se computarán según el número de días trabajados en el periodo de un año anterior a la convocatoria de la elección",
    supuesto := fun s => s.contratoDeterminado && s.duracionContrato ≤ anio,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .definicion,
    texto := "Cada doscientos días trabajados o fracción se computará como un trabajador más",
    supuesto := fun s => s.contratoDeterminado && s.duracionContrato ≤ anio,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

/-- Fijo-discontinuo no representado: infracción en toda lectura. -/
example : veredictoConforme { fijoDiscontinuo := true } = .contradictorio := by decide +kernel

/-- Fijo-discontinuo representado: conforme. -/
example : veredictoConforme { fijoDiscontinuo := true, representado := true } = .robusto := by decide +kernel

/-- Contrato de duración determinada de más de un año, no representado: infracción. -/
example : veredictoConforme { contratoDeterminado := true, duracionContrato := 400 } = .contradictorio := by decide +kernel

/-- Trabajador fijo de plantilla: 1.n1 no aplica, situación conforme. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- 2.a) Fijo-discontinuo: se computa como fijo de plantilla. -/
example : veredictoAplica "2.n1" { fijoDiscontinuo := true } = .robusto := by decide +kernel

/-- 2.a) Contrato determinado de 400 días (> un año): se computa como fijo. -/
example : veredictoAplica "2.n1" { contratoDeterminado := true, duracionContrato := 400 } = .robusto := by decide +kernel

/-- 2.a) Contrato determinado de exactamente un año: no es «superior a un año», no aplica. -/
example : veredictoAplica "2.n1" { contratoDeterminado := true, duracionContrato := 365 } = .contradictorio := by decide +kernel

/-- 2.b) Contrato determinado de 300 días (≤ un año): se computa por días trabajados. -/
example : veredictoAplica "2.n2" { contratoDeterminado := true, duracionContrato := 300 } = .robusto := by decide +kernel

/-- 2.b) Contrato determinado de 400 días: no es «hasta un año», 2.n2 no aplica. -/
example : veredictoAplica "2.n2" { contratoDeterminado := true, duracionContrato := 400 } = .contradictorio := by decide +kernel

/-- 2.b) Con 250 días trabajados, la regla de los doscientos días o fracción aplica. -/
example : veredictoAplica "2.n3" { contratoDeterminado := true, duracionContrato := 200, diasTrabajados := 250 } = .robusto := by decide +kernel

end ET.A72
