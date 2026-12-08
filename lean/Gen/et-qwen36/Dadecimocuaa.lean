import LexBOE
/-!
# ET disposición adicional decimocuarta — Consideración de víctimas del terrorismo a efectos laborales

Modelado:
* La norma es puramente definicional: no hay términos abiertos ni obligaciones,
  prohibiciones, nulidades o efectos que infringir.
* La referencia a la Ley 29/2011, arts. 5 y 33, no se formaliza (es una remisión a
  otra norma); se captura como un Bool del Caso.
* Las referencias a los artículos 37.8 y 40.4 del ET tampoco se formalizan.
-/

namespace ET.Dadecimocuaa
open LexBOE

abbrev Lectura := Unit

/-- Hechos de una situación: si la persona está referida en los arts. 5 y 33 de la
Ley 29/2011 (víctimas del terrorismo). -/
structure Caso where
  victimaTerrorismo : Bool := false
  deriving Repr

def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .definicion,
    texto := "Se consideran incluidas a efectos de lo dispuesto en los artículos 37.8 y 40.4 las personas a las que se refieren los artículos 5 y 33 de la Ley 29/2011, de 22 de septiembre, de Reconocimiento y Protección Integral a las Víctimas del Terrorismo.",
    supuesto := fun s => s.victimaTerrorismo,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- ¿La definición produce su efecto (la conducta se cumple)? -/
def veredictoInclusion (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n =>
    n.modalidad == .definicion && aplica (normas L) n s && n.conducta s

/-- Víctima del terrorismo: conforme en toda lectura (la definición no infringe). -/
example : veredictoConforme { victimaTerrorismo := true } = .robusto := by decide +kernel

/-- No víctima: conforme en toda lectura. -/
example : veredictoConforme { victimaTerrorismo := false } = .robusto := by decide +kernel

/-- Víctima del terrorismo: la definición produce su efecto (inclusión). -/
example : veredictoInclusion { victimaTerrorismo := true } = .robusto := by decide +kernel

/-- No víctima: la definición no produce su efecto. -/
example : veredictoInclusion { victimaTerrorismo := false } = .contradictorio := by decide +kernel

end ET.Dadecimocuaa
