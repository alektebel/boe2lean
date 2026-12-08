import LexBOE
/-!
# ET disposición adicional vigesimoctava — Elecciones a órganos de representación en el
ámbito de las personas artistas (artes escénicas, audiovisuales y musicales) y del
personal técnico o auxiliar

Modelado:
* La antigüedad se mide en días («al menos, veinte días»).
* La disposición rige «como excepción a lo dispuesto en el artículo 69.2» ET: es una
  referencia a otro artículo, por lo que no se formaliza (ref: ET art. 69.2).
* «Mayores de dieciséis años» admite dos lecturas (¿≥ 16 o > 16?): se cuantifica sobre
  una `Lectura`. «Tengan dieciocho años cumplidos» no es ambiguo (≥ 18).
* El ámbito del Real Decreto 1435/1985 se toma como un hecho (`incluidoEnAmbitoRD1435`).
-/

namespace ET.Da_7
open LexBOE

/-- Hechos de una situación de censo electoral en el ámbito de las personas artistas. -/
structure Caso where
  /-- Dedicadas a las actividades artísticas o a las técnicas y auxiliares necesarias. -/
  dedicacionArtisticaOTecnica : Bool := true
  /-- Incluidas en el ámbito de aplicación del Real Decreto 1435/1985, de 1 de agosto. -/
  incluidoEnAmbitoRD1435 : Bool := true
  edad : Nat := 0             -- años cumplidos
  antiguedadDias : Nat := 0   -- días de antigüedad en la empresa
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «mayores de dieciséis años»: ¿quien acaba de cumplir dieciséis ya es «mayor de
  dieciséis años» (true), o la expresión exige haberlos superado (false)? -/
  mayoresIncluyeDieciseis : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

-- NO FORMALIZADO: «Como excepción a lo dispuesto en el artículo 69.2» es una referencia a
-- otro artículo del ET; sólo se registra como ref.
-- ref: ET art. 69.2
-- ref: Real Decreto 1435/1985, de 1 de agosto (ámbito de aplicación)
-- La condición «antigüedad … de, al menos, veinte días» («en ambos casos») se incorpora
-- al supuesto de las dos normas.
def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .efecto,
    destinatario := "las personas dedicadas a las actividades artísticas, así como a las actividades técnicas y auxiliares necesarias para su desarrollo",
    texto := "serán electoras cuando sean mayores de dieciséis años",
    supuesto := fun s => s.dedicacionArtisticaOTecnica && s.incluidoEnAmbitoRD1435
      && (if L.mayoresIncluyeDieciseis then s.edad ≥ 16 else s.edad > 16)
      && s.antiguedadDias ≥ 20,
    conducta := fun _ => true },
  { id := "0.n2", modalidad := .efecto,
    destinatario := "las personas dedicadas a las actividades artísticas, así como a las actividades técnicas y auxiliares necesarias para su desarrollo",
    texto := "elegibles cuando tengan dieciocho años cumplidos",
    supuesto := fun s => s.dedicacionArtisticaOTecnica && s.incluidoEnAmbitoRD1435
      && s.edad ≥ 18 && s.antiguedadDias ≥ 20,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Artista de 17 años con 20 días de antigüedad: electora en ambas lecturas de
«mayores de dieciséis años». -/
example : veredictoEfecto "0.n1" { edad := 17, antiguedadDias := 20 } = .robusto := by decide +kernel

/-- Exactamente 16 años y 20 días de antigüedad: la electividad depende de si
«mayores de dieciséis años» incluye a quien acaba de cumplir esa edad. -/
example : veredictoEfecto "0.n1" { edad := 16, antiguedadDias := 20 } = .interpretativo := by decide +kernel

/-- 16 años con sólo 19 días de antigüedad: falta la antigüedad en toda lectura. -/
example : veredictoEfecto "0.n1" { edad := 16, antiguedadDias := 19 } = .contradictorio := by decide +kernel

/-- 18 años cumplidos y 20 días de antigüedad: elegible en toda lectura. -/
example : veredictoEfecto "0.n2" { edad := 18, antiguedadDias := 20 } = .robusto := by decide +kernel

/-- 17 años: no se alcanzan los dieciocho, no hay efecto de elegibilidad. -/
example : veredictoEfecto "0.n2" { edad := 17, antiguedadDias := 20 } = .contradictorio := by decide +kernel

/-- Fuera del ámbito del Real Decreto 1435/1985: ningún efecto en ninguna lectura. -/
example : veredictoEfecto "0.n1" { edad := 30, antiguedadDias := 100, incluidoEnAmbitoRD1435 := false } = .contradictorio := by decide +kernel

/-- Sin dedicación artística ni técnica: la disposición no alcanza a la persona. -/
example : veredictoEfecto "0.n2" { edad := 30, antiguedadDias := 100, dedicacionArtisticaOTecnica := false } = .contradictorio := by decide +kernel

end ET.Da_7
