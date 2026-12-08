import LexBOE
set_option linter.unusedVariables false in
/-!
# ET art. 80 — Votaciones

Modelado:
* Párrafo único (apartado «0»), una sola regla: para la validez del acuerdo se exige el
  voto favorable (personal, libre, directo y secreto, correo incluido) de la mitad más uno
  de las personas trabajadoras.
* «Mitad más uno» = `n / 2 + 1` (redondeo hacia abajo de la mitad, más uno).
* El voto por correo está expresamente incluido en el texto («incluido el voto por correo»),
  de modo que se cuenta en `votosFavorables`; no es un término abierto.
* El texto no marca excepciones ni términos abiertos («causas justificadas», «razonable»…):
  `Lectura` es `Unit`.
* La consecuencia («para la validez») se modela como obligación cuyo incumplimiento priva de
  validez al acuerdo; el texto no dice «será nulo», así que no se usa `nulidad`.
-/

namespace ET.A80
open LexBOE

/-- «La mitad más uno»: mitad (redondeo hacia abajo) más uno. -/
def mitadMasUno (n : Nat) : Nat := n / 2 + 1

/-- Hechos de una votación en asamblea de trabajadores. -/
structure Caso where
  acuerdoSometidoAAsamblea : Bool := false   -- se somete a la asamblea por los convocantes
  afectaConjuntoTrabajadores : Bool := false -- el acuerdo afecta al conjunto de los trabajadores
  votoPersonal : Bool := true
  votoLibre : Bool := true
  votoDirecto : Bool := true
  votoSecreto : Bool := true
  votosFavorables : Nat := 0                -- incluye el voto por correo
  trabajadores : Nat := 0                   -- personas trabajadoras de la empresa o centro
  deriving Repr

/-- Sin términos abiertos en el texto. -/
abbrev Lectura := Unit

def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .obligacion, destinatario := "la asamblea",
    texto := "se requerirá para la validez de aquellos el voto favorable personal, libre, directo y secreto, incluido el voto por correo, de la mitad más uno de los trabajadores de la empresa o centro de trabajo",
    supuesto := fun s => s.acuerdoSometidoAAsamblea && s.afectaConjuntoTrabajadores,
    conducta := fun s => s.votoPersonal && s.votoLibre && s.votoDirecto && s.votoSecreto &&
      s.votosFavorables ≥ mitadMasUno s.trabajadores }
]

/-! ## Casos de prueba -/

-- El dominio del predicado se anota (`Lectura`) para que `Enumerable` no quede pegado en
-- una metavariable, ya que la lectura no interviene en el cálculo.
def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun (_ : Lectura) => conforme (normas ()) s

/-- Acuerdo sometido que afecta al conjunto, 10 trabajadores y 6 votos favorables
(= mitad más uno): requisito cumplido, conforme en toda lectura. -/
example : veredictoConforme
    { acuerdoSometidoAAsamblea := true, afectaConjuntoTrabajadores := true,
      trabajadores := 10, votosFavorables := 6 } = .robusto := by decide +kernel

/-- 10 trabajadores y sólo 5 votos favorables: no hay mitad más uno, se infringe siempre. -/
example : veredictoConforme
    { acuerdoSometidoAAsamblea := true, afectaConjuntoTrabajadores := true,
      trabajadores := 10, votosFavorables := 5 } = .contradictorio := by decide +kernel

/-- Voto no secreto: aunque haya mayoría, falta una de las cualidades exigidas. -/
example : veredictoConforme
    { acuerdoSometidoAAsamblea := true, afectaConjuntoTrabajadores := true,
      trabajadores := 10, votosFavorables := 6, votoSecreto := false }
    = .contradictorio := by decide +kernel

/-- Sin acuerdo sometido a la asamblea no hay requisito: conforme. -/
example : veredictoConforme
    { acuerdoSometidoAAsamblea := false, trabajadores := 10, votosFavorables := 0 }
    = .robusto := by decide +kernel

/-- 11 trabajadores: mitad más uno es 6 (11/2 + 1); con 6 votos favorables se cumple. -/
example : veredictoConforme
    { acuerdoSometidoAAsamblea := true, afectaConjuntoTrabajadores := true,
      trabajadores := 11, votosFavorables := 6 } = .robusto := by decide +kernel

end ET.A80
