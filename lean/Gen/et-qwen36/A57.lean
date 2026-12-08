import LexBOE
/-!
# ET art. 57 — Procedimiento concursal

Modelado:
* Una única regla: en caso de concurso, a los supuestos de modificación, suspensión y
  extinción colectivas y de sucesión de empresa se aplican las especialidades de la
  Ley Concursal. Se registra como `efecto` automático.
* La remisión a la Ley 22/2003 no se formaliza (ref: Ley 22/2003, de 9 de julio,
  Concursal); sólo se registra el efecto de que sus especialidades se aplican.
* El artículo no contiene términos abiertos: `Lectura := Unit`.
-/

namespace ET.A57
open LexBOE

abbrev Lectura := Unit

/-- Hechos de una situación de procedimiento concursal. -/
structure Caso where
  concurso : Bool := false
  modificacionColectiva : Bool := false
  suspensionColectiva : Bool := false
  extincionColectiva : Bool := false
  sucesionEmpresa : Bool := false
  deriving Repr

def normas (L : Lectura) : Normas Caso := [
  -- ref: Ley 22/2003, de 9 de julio, Concursal (remisión no formalizada)
  { id := "0.n1", modalidad := .efecto,
    texto := "se aplicarán las especialidades previstas en la Ley 22/2003, de 9 de julio, Concursal",
    supuesto := fun s => s.concurso &&
      (s.modificacionColectiva || s.suspensionColectiva || s.extincionColectiva || s.sucesionEmpresa),
    conducta := fun _ => true }
]

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Concurso con extinción colectiva: las especialidades concursales se aplican. -/
example : veredictoEfecto "0.n1" { concurso := true, extincionColectiva := true } = .robusto := by decide +kernel

/-- Concurso con sucesión de empresa: también se aplican. -/
example : veredictoEfecto "0.n1" { concurso := true, sucesionEmpresa := true } = .robusto := by decide +kernel

/-- Sin concurso, aunque haya extinción colectiva: el efecto no se produce. -/
example : veredictoEfecto "0.n1" { extincionColectiva := true } = .contradictorio := by decide +kernel

/-- Hay concurso, pero ningún supuesto colectivo ni de sucesión: el efecto no se produce. -/
example : veredictoEfecto "0.n1" { concurso := true } = .contradictorio := by decide +kernel

/-- Concurso con suspensión colectiva: el efecto se produce. -/
example : veredictoEfecto "0.n1" { concurso := true, suspensionColectiva := true } = .robusto := by decide +kernel

/-- Concurso con modificación colectiva: el efecto se produce. -/
example : veredictoEfecto "0.n1" { concurso := true, modificacionColectiva := true } = .robusto := by decide +kernel

end ET.A57
