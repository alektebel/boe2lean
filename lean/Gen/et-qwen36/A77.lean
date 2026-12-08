import LexBOE
/-!
# ET art. 77 — Las asambleas de trabajadores

Modelado:
* Sin duraciones ni dinero en este artículo; la plantilla y el número de convocantes se
  cuentan en personas (Nat). El «treinta y tres por ciento» se calcula como
  `proporcional plantilla 33 100` (redondeo hacia abajo, como en LexBOE).
* Términos abiertos: «las medidas oportunas» (a1) y «por cualquier otra circunstancia»
  (a2). Los veredictos cuantifican sobre las lecturas.
* «fechadas en el día de la primera» (a2) no se formaliza: LexBOE no modela fechas.
-/

namespace ET.A77
open LexBOE

/-- Hechos de una situación de asamblea de trabajadores. -/
structure Caso where
  -- a1
  reunionAsambleaPermitida : Bool := true   -- n1: ¿se permite la reunión?
  asambleaConvocada : Bool := true
  convocadaPorDelegados : Bool := false
  convocadaPorComite : Bool := false
  trabajadoresConvocantes : Nat := 0
  plantilla : Nat := 100
  asambleaPresididaCorrectamente : Bool := true  -- n3
  garantizaNormalDesarrollo : Bool := true       -- n4
  controlaPresenciaExternos : Bool := true       -- n4
  seTrataAsuntoFueraOrdenDia : Bool := false     -- n5
  convocatoriaComunicada : Bool := true          -- n6
  personasExternasAsisten : Bool := false
  nombresExternosComunicados : Bool := true      -- n6
  medidasAcordadas : Bool := true                -- n7
  medidasIdoneas : Bool := true                  -- n7: hecho, ¿evitan perjuicios?
  -- a2
  trabajoEnTurnos : Bool := false
  insuficienciaLocales : Bool := false
  otraCircunstancia : Bool := false
  noPuedeReunirseSimultaneamente : Bool := false
  reunionesConsideradasUnaSola : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «acordará con este las medidas oportunas»: ¿se exige que las medidas sean
  realmente idóneas para evitar perjuicios (true) o basta cualquier medida acordada? -/
  medidasDebenSerIdoneas : Bool
  /-- a2 «por cualquier otra circunstancia»: ¿vale cualquier circunstancia (true) o sólo
  las comparables a turnos e insuficiencia de locales (false)? -/
  cualquierOtraCircunstancia : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- ref: ET art. 4 (la reunión en asamblea se hace «de conformidad» con él; no se formaliza)
  { id := "1.n1", modalidad := .derecho, destinatario := "los trabajadores de una misma empresa o centro de trabajo",
    texto := "tienen derecho a reunirse en asamblea",
    supuesto := fun _ => true, conducta := fun s => s.reunionAsambleaPermitida },
  { id := "1.n2", modalidad := .permiso,
    destinatario := "los delegados de personal, el comité de empresa o centro de trabajo, o un número de trabajadores",
    texto := "La asamblea podrá ser convocada por los delegados de personal, el comité de empresa o centro de trabajo, o por un número de trabajadores no inferior al treinta y tres por ciento de la plantilla",
    supuesto := fun s => s.asambleaConvocada,
    conducta := fun s => s.convocadaPorDelegados || s.convocadaPorComite ||
      s.trabajadoresConvocantes ≥ proporcional s.plantilla 33 100 },
  { id := "1.n3", modalidad := .obligacion,
    destinatario := "el comité de empresa o los delegados de personal mancomunadamente",
    texto := "La asamblea será presidida, en todo caso, por el comité de empresa o por los delegados de personal mancomunadamente",
    supuesto := fun s => s.asambleaConvocada, conducta := fun s => s.asambleaPresididaCorrectamente },
  { id := "1.n4", modalidad := .obligacion,
    destinatario := "el comité de empresa o los delegados de personal",
    texto := "que serán responsables del normal desarrollo de la misma, así como de la presencia en la asamblea de personas no pertenecientes a la empresa",
    supuesto := fun s => s.asambleaConvocada,
    conducta := fun s => s.garantizaNormalDesarrollo && s.controlaPresenciaExternos },
  { id := "1.n5", modalidad := .prohibicion,
    texto := "Solo podrá tratarse en ella de asuntos que figuren previamente incluidos en el orden del día",
    supuesto := fun s => s.asambleaConvocada, conducta := fun s => s.seTrataAsuntoFueraOrdenDia },
  { id := "1.n6", modalidad := .obligacion, destinatario := "La presidencia",
    texto := "La presidencia comunicará al empresario la convocatoria y los nombres de las personas no pertenecientes a la empresa que vayan a asistir a la asamblea",
    supuesto := fun s => s.asambleaConvocada,
    conducta := fun s => s.convocatoriaComunicada &&
      (!s.personasExternasAsisten || s.nombresExternosComunicados) },
  { id := "1.n7", modalidad := .obligacion, destinatario := "La presidencia",
    texto := "acordará con este las medidas oportunas para evitar perjuicios en la actividad normal de la empresa",
    supuesto := fun s => s.asambleaConvocada,
    conducta := fun s => s.medidasAcordadas && (!L.medidasDebenSerIdoneas || s.medidasIdoneas) },
  -- a2. «fechadas en el día de la primera» no se formaliza: LexBOE no modela fechas.
  { id := "2.n1", modalidad := .definicion,
    texto := "las diversas reuniones parciales que hayan de celebrarse se considerarán como una sola y fechadas en el día de la primera",
    supuesto := fun s => (s.trabajoEnTurnos || s.insuficienciaLocales ||
        (s.otraCircunstancia && L.cualquierOtraCircunstancia)) && s.noPuedeReunirseSimultaneamente,
    conducta := fun s => s.reunionesConsideradasUnaSola }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

def veredictoConsideraUnaSola (s : Caso) : Veredicto :=
  veredicto fun L =>
    let ns := normas L
    ns.any fun n => n.id == "2.n1" && aplica ns n s && n.conducta s

/-- Situación normal: asamblea convocada, presidida y comunicada: conforme en toda lectura. -/
example : veredictoConforme {} = .robusto := by decide +kernel

/-- Se trata un asunto no incluido en el orden del día: n5 lo prohíbe siempre. -/
example : veredictoConforme { seTrataAsuntoFueraOrdenDia := true } = .contradictorio := by decide +kernel

/-- La presidencia no comunica la convocatoria: infracción en toda lectura. -/
example : veredictoConforme { convocatoriaComunicada := false } = .contradictorio := by decide +kernel

/-- Se impide la reunión: el derecho de n1 se infringe en toda lectura. -/
example : veredictoConforme { reunionAsambleaPermitida := false } = .contradictorio := by decide +kernel

/-- Medidas acordadas pero que no evitan perjuicios: ¿son «oportunas»? Depende de la lectura. -/
example : veredictoConforme { medidasIdoneas := false } = .interpretativo := by decide +kernel

/-- Turnos y reunión simultánea imposible: las reuniones parciales cuentan como una sola. -/
example : veredictoConsideraUnaSola
    { trabajoEnTurnos := true, noPuedeReunirseSimultaneamente := true } = .robusto := by decide +kernel

/-- Insuficiencia de locales, sin imposibilidad de reunión simultánea: no aplica 2.n1. -/
example : veredictoConsideraUnaSola { trabajoEnTurnos := true } = .contradictorio := by decide +kernel

/-- «Cualquier otra circunstancia»: sólo cuenta si la lectura la admite. -/
example : veredictoConsideraUnaSola
    { otraCircunstancia := true, noPuedeReunirseSimultaneamente := true } = .interpretativo := by decide +kernel

/-- Con turnos e insuficiencia de locales a la vez, la lectura de «otra circunstancia» es
irrelevante: sigue aplicándose 2.n1 en toda lectura. -/
example : veredictoConsideraUnaSola
    { trabajoEnTurnos := true, insuficienciaLocales := true, otraCircunstancia := true,
      noPuedeReunirseSimultaneamente := true } = .robusto := by decide +kernel

end ET.A77
