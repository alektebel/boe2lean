import LexBOE
/-!
# ET art. 60 — Prescripción

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador: el ET cuenta meses
  de calendario).
* El apartado 1 remite a la LISOS (RDL 5/2000): sus plazos concretos no se formalizan;
  si la prescripción ha vencido es un hecho externo que el caso aporta (`plazoLisosVencido`).
* El alcance del tope de seis meses («en todo caso») es ambiguo entre regir para todas las
  faltas o sólo para las muy graves: un `Bool` de `Lectura`; los veredictos cuantifican.
-/

namespace ET.A60
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de prescripción. -/
structure Caso where
  -- a60.1
  infraccionEmpresario : Bool := false
  /-- ¿Ha vencido el plazo de prescripción según la LISOS? (plazo externo, no formalizable) -/
  plazoLisosVencido : Bool := false
  -- a60.2 («Respecto a los trabajadores»)
  faltaLeve : Bool := false
  faltaGrave : Bool := false
  faltaMuyGrave : Bool := false
  diasDesdeConocimiento : Nat := 0   -- días desde que la empresa tuvo conocimiento de la comisión
  diasDesdeComision : Nat := 0       -- días desde que se cometió la falta
  deriving Repr

/-- Ambigüedades del texto: una lectura por aparición. -/
structure Lectura where
  /-- a60.2 «y, en todo caso, a los seis meses de haberse cometido»: ¿el tope de seis meses
  desde la comisión rige también para las leves y las graves (true), o sólo para las muy
  graves (false)? -/
  topeSemestralGeneral : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a60.1: el plazo lo fija la LISOS (ref: RDL 5/2000, de 4 de agosto); no se calcula aquí,
  -- se externaliza en `plazoLisosVencido`.
  { id := "1.n1", modalidad := .efecto, destinatario := "empresario",
    texto := "Las infracciones cometidas por el empresario prescribirán conforme a lo establecido en el texto refundido de la Ley sobre Infracciones y Sanciones en el Orden Social, aprobado por el Real Decreto Legislativo 5/2000, de 4 de agosto",
    supuesto := fun s => s.infraccionEmpresario,
    conducta := fun s => s.plazoLisosVencido },
  { id := "2.n1", modalidad := .efecto,
    texto := "las faltas leves prescribirán a los diez días",
    supuesto := fun s => s.faltaLeve,
    conducta := fun s => s.diasDesdeConocimiento ≥ 10 || (L.topeSemestralGeneral && s.diasDesdeComision ≥ 6 * mes) },
  { id := "2.n2", modalidad := .efecto,
    texto := "las graves, a los veinte días",
    supuesto := fun s => s.faltaGrave,
    conducta := fun s => s.diasDesdeConocimiento ≥ 20 || (L.topeSemestralGeneral && s.diasDesdeComision ≥ 6 * mes) },
  { id := "2.n3", modalidad := .efecto,
    texto := "las muy graves, a los sesenta días a partir de la fecha en que la empresa tuvo conocimiento de su comisión y, en todo caso, a los seis meses de haberse cometido",
    supuesto := fun s => s.faltaMuyGrave,
    conducta := fun s => s.diasDesdeConocimiento ≥ 60 || s.diasDesdeComision ≥ 6 * mes }
]

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- a60.1: infracción del empresario ya prescrita según la LISOS → efecto en toda lectura.
example : veredictoEfecto "1.n1" { infraccionEmpresario := true, plazoLisosVencido := true } = .robusto := by decide +kernel

-- a60.1: aún no ha prescrito → ningún efecto.
example : veredictoEfecto "1.n1" { infraccionEmpresario := true, plazoLisosVencido := false } = .contradictorio := by decide +kernel

-- a60.1: la infracción no es del empresario → la norma no aplica, aunque haya prescrito.
example : veredictoEfecto "1.n1" { infraccionEmpresario := false, plazoLisosVencido := true } = .contradictorio := by decide +kernel

-- a60.2: falta leve conocida hace justo 10 días → prescribe.
example : veredictoEfecto "2.n1" { faltaLeve := true, diasDesdeConocimiento := 10 } = .robusto := by decide +kernel

-- a60.2: leve conocida hace 9 días, comisión reciente → no prescribe.
example : veredictoEfecto "2.n1" { faltaLeve := true, diasDesdeConocimiento := 9, diasDesdeComision := 5 } = .contradictorio := by decide +kernel

-- a60.2: falta grave conocida hace 20 días → prescribe.
example : veredictoEfecto "2.n2" { faltaGrave := true, diasDesdeConocimiento := 20 } = .robusto := by decide +kernel

-- a60.2: muy grave conocida hace 60 días → prescribe.
example : veredictoEfecto "2.n3" { faltaMuyGrave := true, diasDesdeConocimiento := 60 } = .robusto := by decide +kernel

-- a60.2: muy grave cometida hace seis meses (180 días) → prescribe por el tope.
example : veredictoEfecto "2.n3" { faltaMuyGrave := true, diasDesdeComision := 180 } = .robusto := by decide +kernel

/-- Leve conocida hace 5 días y cometida hace 200: prescribe sólo si el tope de seis meses
rige también para las leves («en todo caso» es ambiguo). -/
example : veredictoEfecto "2.n1" { faltaLeve := true, diasDesdeConocimiento := 5, diasDesdeComision := 200 } = .interpretativo := by decide +kernel

end ET.A60
