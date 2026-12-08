import LexBOE
/-!
# ET art. 79 — Convocatoria

Modelado:
* El único plazo del artículo («cuarenta y ocho horas de antelación, como mínimo») es
  exacto, no abierto: se mide en horas (`Nat`), no se aproxima a días.
* No hay términos abiertos ni remisiones a convenios: `Lectura := Unit`, y los
  veredictos cuantifican sobre la única lectura.
* Dos obligaciones: comunicar la convocatoria (con orden del día y ≥ 48 h de
  antelación) y acusar recibo.
-/

namespace ET.A79
open LexBOE

/-- Sin términos abiertos en el artículo: una única lectura. -/
abbrev Lectura := Unit

/-- Hechos de una situación de convocatoria. -/
structure Caso where
  hayConvocatoria : Bool := true
  ordenDelDiaExpresado : Bool := true
  antelacionHoras : Nat := 0        -- horas de antelación de la comunicación
  reciboAcusado : Bool := false
  deriving Repr

def normas (L : Lectura) : Normas Caso := [
  -- «La convocatoria, con expresión del orden del día propuesto por los convocantes,
  -- se comunicará al empresario con cuarenta y ocho horas de antelación, como mínimo»
  { id := "0.n1", modalidad := .obligacion, destinatario := "los convocantes",
    texto := "La convocatoria, con expresión del orden del día propuesto por los convocantes, se comunicará al empresario con cuarenta y ocho horas de antelación, como mínimo",
    supuesto := fun s => s.hayConvocatoria,
    conducta := fun s => s.ordenDelDiaExpresado && s.antelacionHoras ≥ 48 },
  -- «debiendo este acusar recibo»
  { id := "0.n2", modalidad := .obligacion, destinatario := "el empresario",
    texto := "debiendo este acusar recibo",
    supuesto := fun s => s.hayConvocatoria,
    conducta := fun s => s.reciboAcusado }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Convocatoria con orden del día, 48 h exactas de antelación y recibo acusado: conforme. -/
example : veredictoConforme { antelacionHoras := 48, reciboAcusado := true } = .robusto := by decide +kernel

/-- Antelación de sólo 24 h: infringe n1 en toda lectura. -/
example : veredictoConforme { antelacionHoras := 24, reciboAcusado := true } = .contradictorio := by decide +kernel

/-- Sin acusar recibo: infringe n2 en toda lectura. -/
example : veredictoConforme { antelacionHoras := 48, reciboAcusado := false } = .contradictorio := by decide +kernel

/-- Sin expresión del orden del día: infringe n1 aunque se cumpla el plazo. -/
example : veredictoConforme
    { ordenDelDiaExpresado := false, antelacionHoras := 48, reciboAcusado := true }
    = .contradictorio := by decide +kernel

/-- Sin convocatoria: ningún supuesto se cumple, situación conforme. -/
example : veredictoConforme { hayConvocatoria := false } = .robusto := by decide +kernel

end ET.A79
