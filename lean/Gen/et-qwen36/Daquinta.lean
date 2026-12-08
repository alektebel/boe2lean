import LexBOE
/-!
# ET disposición adicional quinta — Personal de alta dirección

Modelado:
* El artículo contiene una única regla: las retribuciones del personal de alta
  dirección gozan de las garantías del salario de los artículos 27.2, 29, 32 y 33.
* Las referencias a otros artículos no se formalizan (se citan en comentario);
  su contenido se toma como un único hecho `garantiasSalario`.
* El texto no contiene términos abiertos ni discrecionales: `Lectura := Unit`.
-/

namespace ET.Daquinta
open LexBOE

/-- Hechos de una situación de personal de alta dirección. -/
structure Caso where
  /-- La persona afectada es personal de alta dirección. -/
  altaDireccion : Bool := true
  /-- Sus retribuciones gozan de las garantías del salario. -/
  garantiasSalario : Bool := true
  deriving Repr

/-- Sin términos abiertos: una única lectura. -/
abbrev Lectura := Unit

-- ref: ET art. 27.2, 29, 32 y 33 (el contenido de las garantías del salario
-- no se formaliza; se recoge como el hecho `garantiasSalario`).
def normas (_L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .derecho, destinatario := "personal de alta dirección",
    texto := "Las retribuciones del personal de alta dirección gozarán de las garantías del salario establecidas en los artículos 27.2, 29, 32 y 33.",
    supuesto := fun s => s.altaDireccion,
    conducta := fun s => s.garantiasSalario }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun _L => conforme (normas _L) s

/-- Alta dirección sin garantías salarial: se infringe el derecho en toda lectura. -/
example : veredictoConforme { altaDireccion := true, garantiasSalario := false } = .contradictorio := by decide +kernel

/-- Alta dirección con garantías: conforme. -/
example : veredictoConforme { altaDireccion := true, garantiasSalario := true } = .robusto := by decide +kernel

/-- No es personal de alta dirección: la norma no aplica, conforme. -/
example : veredictoConforme { altaDireccion := false, garantiasSalario := false } = .robusto := by decide +kernel

end ET.Daquinta
