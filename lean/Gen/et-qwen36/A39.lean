import LexBOE
/-!
# ET art. 39 — Movilidad funcional

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 12 meses, «bienio» = 24 meses.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* El apartado 4 se modela como una única obligación con conducta disyuntiva: las tres
  vías de cumplimiento (acuerdo, sometimiento a MSCT, convenio) son alternativas, no
  obligaciones acumulativas.
-/

namespace ET.A39
open LexBOE

def mes : Nat := 30
def anio : Nat := 12 * mes
def bienio : Nat := 2 * anio

/-- Hechos de una situación de movilidad funcional. -/
structure Caso where
  -- a1
  movilidadFuncional : Bool := false
  titulacionExigible : Bool := false
  trabajadorTitulado : Bool := false
  movilidadHumillante : Bool := false
  -- a2
  funcionesNoGrupo : Bool := false
  hayRazonesTecnicas : Bool := false
  duracionEncomienda : Nat := 0          -- días
  diasImprescindibles : Nat := 0         -- días
  comunicaDecision : Bool := false
  comunicaRazones : Bool := false
  encomiendaFuncionesSuperiores : Bool := false
  duracionEncomiendaSuperior : Nat := 0  -- días
  ventanaEncomienda : Nat := anio        -- días (anio o bienio)
  reclamaAscenso : Bool := false
  reclamaCobertura : Bool := false
  reclamaDiferenciaSalarial : Bool := false
  negativaEmpresa : Bool := false
  informeComite : Bool := false
  reclamaJurisdiccion : Bool := false
  negociacionColectiva : Bool := false
  periodosDistintosEstablecidos : Bool := false
  -- a3
  funcionesRealizadas : Bool := false
  retribucionCorrespondiente : Bool := false
  encomiendaFuncionesInferiores : Bool := false
  mantieneRetribucionOrigen : Bool := false
  despidoObjetivoInvocado : Bool := false
  -- a4
  cambioFunciones : Bool := false
  incluidoEnArticulo : Bool := false
  acuerdoPartes : Bool := false
  sometimientoMSCT : Bool := false
  convenioEstableceReglas : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «precisas para ejercer la prestación laboral»: ¿se exige la titulación precisa? -/
  titulacionPrecisa : Bool
  /-- a1 «con respeto a la dignidad del trabajador»: ¿la circunstancia humillante afecta a la dignidad? -/
  dignidadAfectada : Bool
  /-- a2 «razones técnicas u organizativas que la justifiquen»: ¿existen razones que justifiquen? -/
  razonesJustifican : Bool
  /-- a2 «el tiempo imprescindible para su atención»: ¿el tiempo es estrictamente imprescindible? -/
  tiempoImprescindible : Bool
  /-- a2 «si a ello no obsta lo dispuesto en convenio colectivo»: ¿obsta el convenio? -/
  convenioNoObsta : Bool
  /-- a2 «conforme a las reglas en materia de ascensos aplicables en la empresa»: ¿se cumplen? -/
  reglasAscensos : Bool
  /-- a3 «funciones distintas de las habituales»: ¿son distintas de las habituales? -/
  funcionesDistintasHabituales : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].flatMap fun f =>
        [true, false].map fun g => ⟨a, b, c, d, e, f, g⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "se efectuará de acuerdo a las titulaciones académicas o profesionales precisas para ejercer la prestación laboral",
    supuesto := fun s => s.movilidadFuncional && s.titulacionExigible,
    conducta := fun s => s.trabajadorTitulado && L.titulacionPrecisa },
  { id := "1.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "con respeto a la dignidad del trabajador",
    supuesto := fun s => s.movilidadFuncional,
    conducta := fun s => !(s.movilidadHumillante && L.dignidadAfectada) },
  -- a2
  { id := "2.n1", modalidad := .prohibicion,
    texto := "solo será posible si existen, además, razones técnicas u organizativas que la justifiquen y por el tiempo imprescindible para su atención",
    supuesto := fun s => s.movilidadFuncional && s.funcionesNoGrupo,
    conducta := fun s => !(s.hayRazonesTecnicas && L.razonesJustifican &&
      (s.duracionEncomienda ≤ s.diasImprescindibles || !L.tiempoImprescindible)) },
  { id := "2.n2", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario deberá comunicar su decisión y las razones de esta a los representantes de los trabajadores",
    supuesto := fun s => s.movilidadFuncional && s.funcionesNoGrupo,
    conducta := fun s => s.comunicaDecision && s.comunicaRazones },
  { id := "2.n3", modalidad := .permiso, destinatario := "el trabajador",
    texto := "el trabajador podrá reclamar el ascenso",
    supuesto := fun s => s.encomiendaFuncionesSuperiores &&
      s.duracionEncomiendaSuperior > (if s.ventanaEncomienda ≥ bienio then 8 * mes else 6 * mes) &&
      L.convenioNoObsta,
    conducta := fun s => s.reclamaAscenso },
  { id := "2.n4", modalidad := .permiso, destinatario := "el trabajador",
    texto := "la cobertura de la vacante correspondiente a las funciones por él realizadas",
    supuesto := fun s => s.encomiendaFuncionesSuperiores &&
      s.duracionEncomiendaSuperior > (if s.ventanaEncomienda ≥ bienio then 8 * mes else 6 * mes),
    conducta := fun s => s.reclamaCobertura },
  { id := "2.n5", modalidad := .permiso, destinatario := "el trabajador",
    texto := "sin perjuicio de reclamar la diferencia salarial correspondiente",
    supuesto := fun s => s.encomiendaFuncionesSuperiores &&
      s.duracionEncomiendaSuperior > (if s.ventanaEncomienda ≥ bienio then 8 * mes else 6 * mes),
    conducta := fun s => s.reclamaDiferenciaSalarial },
  { id := "2.n6", modalidad := .efecto,
    texto := "Estas acciones serán acumulables",
    supuesto := fun s => s.reclamaAscenso && s.reclamaCobertura,
    conducta := fun _ => true },
  { id := "2.n7", modalidad := .permiso, destinatario := "el trabajador",
    texto := "el trabajador podrá reclamar ante la jurisdicción social",
    supuesto := fun s => s.negativaEmpresa && s.informeComite,
    conducta := fun s => s.reclamaJurisdiccion },
  { id := "2.n8", modalidad := .permiso,
    texto := "se podrán establecer periodos distintos de los expresados en este artículo a efectos de reclamar la cobertura de vacantes",
    supuesto := fun s => s.negociacionColectiva,
    conducta := fun s => s.periodosDistintosEstablecidos },
  -- a3
  { id := "3.n1", modalidad := .derecho, destinatario := "El trabajador", excepcionDe := ["3.n2"],
    texto := "El trabajador tendrá derecho a la retribución correspondiente a las funciones que efectivamente realice",
    supuesto := fun s => s.movilidadFuncional && s.funcionesRealizadas,
    conducta := fun s => s.retribucionCorrespondiente },
  { id := "3.n2", modalidad := .derecho, destinatario := "El trabajador",
    texto := "salvo en los casos de encomienda de funciones inferiores, en los que mantendrá la retribución de origen",
    supuesto := fun s => s.encomiendaFuncionesInferiores,
    conducta := fun s => s.mantieneRetribucionOrigen },
  { id := "3.n3", modalidad := .prohibicion,
    texto := "No cabrá invocar como causa de despido objetivo la ineptitud sobrevenida o la falta de adaptación en los supuestos de realización de funciones distintas de las habituales como consecuencia de la movilidad funcional",
    supuesto := fun s => s.movilidadFuncional && L.funcionesDistintasHabituales,
    conducta := fun s => s.despidoObjetivoInvocado },
  -- a4
  -- ref: ET art. 41 (modificaciones sustanciales de condiciones de trabajo)
  -- Las vías de 4.n2 y 4.n3 son alternativas de cumplimiento de 4.n1; se modelan en la conducta disyuntiva.
  { id := "4.n1", modalidad := .obligacion,
    texto := "requerirá el acuerdo de las partes o, en su defecto, el sometimiento a las reglas previstas para las modificaciones sustanciales de condiciones de trabajo o a las que a tal fin se hubieran establecido en convenio colectivo",
    supuesto := fun s => s.cambioFunciones && !s.incluidoEnArticulo,
    conducta := fun s => s.acuerdoPartes || s.sometimientoMSCT || s.convenioEstableceReglas }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- a1: movilidad con titulación exigible y trabajador no titulado: infracción en toda lectura. -/
example : veredictoConforme { movilidadFuncional := true, titulacionExigible := true, trabajadorTitulado := false } = .contradictorio := by decide +kernel

/-- a1: movilidad con titulación exigible y trabajador titulado: depende de si la titulación es «precisa». -/
example : veredictoConforme { movilidadFuncional := true, titulacionExigible := true, trabajadorTitulado := true } = .interpretativo := by decide +kernel

/-- a1: movilidad humillante: la afectación a la dignidad depende de la lectura. -/
example : veredictoConforme { movilidadFuncional := true, movilidadHumillante := true } = .interpretativo := by decide +kernel

/-- a2: movilidad a funciones no del grupo sin comunicar: infracción en toda lectura. -/
example : veredictoConforme { movilidadFuncional := true, funcionesNoGrupo := true, comunicaDecision := false } = .contradictorio := by decide +kernel

/-- a2: movilidad con razones técnicas pero sin justificación: depende de la lectura. -/
example : veredictoConforme { movilidadFuncional := true, funcionesNoGrupo := true, hayRazonesTecnicas := true, comunicaDecision := true, comunicaRazones := true } = .interpretativo := by decide +kernel

/-- a2: reclamación de ascenso y cobertura acumulables: efecto en toda lectura. -/
example : veredictoEfecto "2.n6" { encomiendaFuncionesSuperiores := true, duracionEncomiendaSuperior := 7 * mes, ventanaEncomienda := anio, reclamaAscenso := true, reclamaCobertura := true } = .robusto := by decide +kernel

/-- a3: movilidad funcional sin retribución correspondiente: infracción en toda lectura. -/
example : veredictoConforme { movilidadFuncional := true, funcionesRealizadas := true } = .contradictorio := by decide +kernel

/-- a3: encomienda de funciones inferiores sin mantener retribución de origen: infracción. -/
example : veredictoConforme { encomiendaFuncionesInferiores := true } = .contradictorio := by decide +kernel

/-- a3: despido objetivo por ineptitud en movilidad: depende de si las funciones son «distintas de las habituales». -/
example : veredictoConforme { movilidadFuncional := true, despidoObjetivoInvocado := true } = .interpretativo := by decide +kernel

/-- a4: cambio de funciones sin ninguna vía de cumplimiento: infracción en toda lectura. -/
example : veredictoConforme { cambioFunciones := true } = .contradictorio := by decide +kernel

/-- a4: cambio de funciones con acuerdo de las partes: conforme. -/
example : veredictoConforme { cambioFunciones := true, acuerdoPartes := true } = .robusto := by decide +kernel

/-- a4: cambio de funciones con sometimiento a MSCT: conforme. -/
example : veredictoConforme { cambioFunciones := true, sometimientoMSCT := true } = .robusto := by decide +kernel

end ET.A39
