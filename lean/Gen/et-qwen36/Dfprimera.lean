import LexBOE
/-!
# ET Disposición final primera — Título competencial

Modelado:
* Artículo puramente enunciativo: no crea obligaciones, prohibiciones ni permisos, sino que
  fija la base constitucional y el reparto de competencias.
* No hay términos abiertos: «competencia exclusiva», «legislación laboral» y «sin perjuicio»
  son categorías jurídicas cerradas. `Lectura := Unit`.
* Las reglas se modelan como efectos y definiciones; su contenido es declarativo.
-/

namespace ET.Dfprimera
open LexBOE

/-- Hechos de una situación relativa al título competencial. -/
structure Caso where
  leyDictada : Bool := true
  baseConstitucional : Bool := true
  competenciaExclusivaEstado : Bool := true
  ejecucionPorCCAA : Bool := false
  deriving Repr

abbrev Lectura := Unit

def normas (_L : Lectura) : Normas Caso := [
  -- ref: Constitución Española art. 149.1.7.ª (referencia externa, no formalizada)
  { id := "0.n1", modalidad := .efecto,
    texto := "Esta ley se dicta de acuerdo con lo establecido en el artículo 149.1.7.ª de la Constitución Española",
    supuesto := fun s => s.leyDictada,
    conducta := fun s => s.baseConstitucional },
  { id := "0.n2", modalidad := .definicion, destinatario := "al Estado",
    texto := "que atribuye al Estado la competencia exclusiva en materia de legislación laboral",
    supuesto := fun s => s.leyDictada,
    conducta := fun s => s.competenciaExclusivaEstado },
  { id := "0.n3", modalidad := .efecto, destinatario := "los órganos de las comunidades autónomas",
    texto := "sin perjuicio de su ejecución por los órganos de las comunidades autónomas",
    supuesto := fun s => s.leyDictada && s.competenciaExclusivaEstado,
    conducta := fun s => s.ejecucionPorCCAA }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Al no haber normas infringibles, toda situación es conforme. -/
example : veredictoConforme {} = .robusto := by decide +kernel

/-- El efecto de encaje constitucional se produce por defecto. -/
example : veredictoEfecto "0.n1" {} = .robusto := by decide +kernel

/-- La ejecución por las CCAA sólo produce efecto si se asume como hecho. -/
example : veredictoEfecto "0.n3" { ejecucionPorCCAA := true } = .robusto := by decide +kernel

end ET.Dfprimera
