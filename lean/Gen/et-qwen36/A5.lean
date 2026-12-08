import LexBOE
/-!
# ET art. 5 — Deberes laborales

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* La remisión «en los términos fijados en esta ley» (d) no se formaliza como término
  abierto: es una referencia a los términos que la propia ley fija (ref: ET art. 21).
-/

namespace ET.A5
open LexBOE

/-- Hechos de una situación de deberes laborales. -/
structure Caso where
  trabajador : Bool := true
  cumpleObligacionesPuesto : Bool := true
  medidasAdoptadas : Bool := true
  observaMedidasPrevencion : Bool := true
  hayOrdenes : Bool := false
  cumpleOrdenes : Bool := true
  concurrenteActividad : Bool := false
  contribuyeProductividad : Bool := true
  hayDeberesContrato : Bool := false
  cumpleContrato : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a) «de conformidad con las reglas de la buena fe y diligencia»: ¿el cumplimiento de las
  obligaciones del puesto se rige por las reglas de la buena fe y diligencia? -/
  buenaFeDiligencia : Bool
  /-- c) «en el ejercicio regular de sus facultades directivas»: ¿las órdenes se imparten en
  el ejercicio regular de las facultades directivas? -/
  ejercicioRegular : Bool
  /-- f) «en su caso»: ¿son exigibles los deberes derivados del contrato de trabajo? -/
  enSuCaso : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "Cumplir con las obligaciones concretas de su puesto de trabajo, de conformidad con las reglas de la buena fe y diligencia",
    supuesto := fun s => s.trabajador && L.buenaFeDiligencia,
    conducta := fun s => s.cumpleObligacionesPuesto },
  { id := "0.n2", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "Observar las medidas de prevención de riesgos laborales que se adopten",
    supuesto := fun s => s.trabajador && s.medidasAdoptadas,
    conducta := fun s => s.observaMedidasPrevencion },
  { id := "0.n3", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "Cumplir las órdenes e instrucciones del empresario en el ejercicio regular de sus facultades directivas",
    supuesto := fun s => s.trabajador && s.hayOrdenes && L.ejercicioRegular,
    conducta := fun s => s.cumpleOrdenes },
  -- ref: «en los términos fijados en esta ley» (remisión a los términos de concurrencia del ET)
  { id := "0.n4", modalidad := .prohibicion, destinatario := "Los trabajadores",
    texto := "No concurrir con la actividad de la empresa, en los términos fijados en esta ley",
    supuesto := fun s => s.trabajador,
    conducta := fun s => s.concurrenteActividad },
  { id := "0.n5", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "Contribuir a la mejora de la productividad",
    supuesto := fun s => s.trabajador,
    conducta := fun s => s.contribuyeProductividad },
  { id := "0.n6", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "Cuantos se deriven, en su caso, de los respectivos contratos de trabajo",
    supuesto := fun s => s.trabajador && s.hayDeberesContrato && L.enSuCaso,
    conducta := fun s => s.cumpleContrato }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Trabajador que cumple todos los deberes: conforme en toda lectura. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- No observa las medidas de prevención: infracción en toda lectura (n2 no depende de
ningún término abierto). -/
example : veredictoConforme { observaMedidasPrevencion := false } = .contradictorio := by decide +kernel

/-- Concurre con la actividad de la empresa: la prohibición se infringe en toda lectura. -/
example : veredictoConforme { concurrenteActividad := true } = .contradictorio := by decide +kernel

/-- No cumple una orden del empresario: depende de si el ejercicio es «regular». -/
example : veredictoConforme { hayOrdenes := true, cumpleOrdenes := false } = .interpretativo := by decide +kernel

/-- No cumple las obligaciones del puesto: depende de la lectura de «buena fe y diligencia». -/
example : veredictoConforme { cumpleObligacionesPuesto := false } = .interpretativo := by decide +kernel

/-- No cumple los deberes del contrato: depende de la lectura de «en su caso». -/
example : veredictoConforme { hayDeberesContrato := true, cumpleContrato := false } = .interpretativo := by decide +kernel

end ET.A5
