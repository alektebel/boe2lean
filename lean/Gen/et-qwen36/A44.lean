import LexBOE
/-!
# ET art. 44 — La sucesión de empresa

Modelado:
* Duraciones en días; «año» = 365 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las referencias a otros artículos o leyes (LGSS, arts. 40.2 y 41.4, normativa de
  pensiones) no se formalizan; se mencionan en comentarios.
-/

namespace ET.A44
open LexBOE

def anio : Nat := 365

/-- Hechos de una situación de sucesión de empresa. -/
structure Caso where
  -- a1, a2
  cambioTitularidad : Bool := false
  entidadEconomica : Bool := false
  mediosOrganizados : Bool := true
  actividadAccesoria : Bool := false   -- la actividad es accesoria, no esencial
  relacionExtinguida : Bool := false
  subrogacionRealizada : Bool := false
  -- a3
  actoInterVivos : Bool := true
  obligacionesPendientes : Bool := false
  diasDesdeTransmision : Nat := 0      -- días desde la transmisión
  respuestaSolidaria : Bool := false
  cesionDelictiva : Bool := false
  respuestaSolidariaPosterior : Bool := false
  -- a4
  pactoEnContrario : Bool := false
  trabajadoresAfectados : Bool := false
  convenioOrigenAplicado : Bool := false
  convenioExpirado : Bool := false
  convenioNuevoAplicable : Bool := false
  -- a5
  conservaAutonomia : Bool := false
  mandatoExtinguido : Bool := false
  siguenEjerciendoFunciones : Bool := false
  -- a6, a7
  hayRepresentantesLegales : Bool := true
  informacionFacilitada : Bool := true
  trabajadoresPosiblementeAfectados : Bool := false
  -- a8
  informacionAntesDeTransmision : Bool := true
  diasAntelacion : Nat := 30
  comunicacionAntesDeAfectar : Bool := true
  fusionOEscision : Bool := false
  informacionEnConvocatoria : Bool := true
  -- a9
  medidasLaboralesPrevistas : Bool := false
  periodoConsultasIniciado : Bool := false
  consultasAntesDeMedidas : Bool := true
  negociacionRealizada : Bool := true
  negociacionLeal : Bool := true
  trasladosColectivos : Bool := false
  modificacionCondicionesColectiva : Bool := false
  ajusteProcedimiento : Bool := false
  -- a10
  decisionAdoptadaPorControlante : Bool := false
  obligacionesExigibles : Bool := false
  justificacionInvocada : Bool := false
  justificacionTomadaEnConsideracion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «entendida como un conjunto de medios organizados a fin de llevar a cabo una
  actividad económica, esencial o accesoria»: ¿la identidad exige actividad esencial (true)
  o basta una actividad accesoria (false)? -/
  identidadEstricta : Bool
  /-- a7 «los trabajadores que pudieren resultar afectados por la transmisión»: ¿basta la
  mera posibilidad (true) o se exige una afectación efectiva (false)? -/
  pudierenAfectados : Bool
  /-- a8 y a9 «con la suficiente antelación»: ¿exige un plazo mínimo de treinta días (true)
  o basta cualquier comunicación previa (false)? -/
  antelacionEstricta : Bool
  /-- a9 «modificaciones sustanciales de las condiciones de trabajo»: ¿la modificación del
  caso es sustancial (true) o no lo es (false)? -/
  sustancial : Bool
  /-- a9 «deberán negociar de buena fe»: ¿la lectura exige lealtad negocial estricta (true)
  o basta la negociación efectiva (false)? -/
  buenaFe : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].map fun e => ⟨a, b, c, d, e⟩

/-- ¿Existe sucesión de empresa a los efectos del artículo? -/
def sucesion (s : Caso) (L : Lectura) : Bool :=
  s.cambioTitularidad && s.entidadEconomica && s.mediosOrganizados &&
    (!L.identidadEstricta || !s.actividadAccesoria)

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .efecto,
    texto := "no extinguirá por sí mismo la relación laboral",
    supuesto := fun s => s.cambioTitularidad,
    conducta := fun s => !s.relacionExtinguida },
  -- NO FORMALIZADO: «en los términos previstos en su normativa específica» (remisión a la
  -- normativa específica de compromisos de pensiones y protección social complementaria).
  { id := "1.n2", modalidad := .efecto, destinatario := "el nuevo empresario",
    texto := "quedando el nuevo empresario subrogado en los derechos y obligaciones laborales y de Seguridad Social del anterior",
    supuesto := fun s => s.cambioTitularidad,
    conducta := fun s => s.subrogacionRealizada },
  -- a2
  { id := "2.n1", modalidad := .definicion,
    texto := "se considerará que existe sucesión de empresa cuando la transmisión afecte a una entidad económica que mantenga su identidad",
    supuesto := fun s => s.cambioTitularidad && s.entidadEconomica && s.mediosOrganizados &&
      (!L.identidadEstricta || !s.actividadAccesoria),
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .definicion,
    texto := "entendida como un conjunto de medios organizados a fin de llevar a cabo una actividad económica, esencial o accesoria",
    supuesto := fun s => s.entidadEconomica,
    conducta := fun s => s.mediosOrganizados },
  -- a3
  -- ref: legislación de Seguridad Social («Sin perjuicio de lo establecido en…»)
  { id := "3.n1", modalidad := .obligacion, destinatario := "el cedente y el cesionario",
    texto := "responderán solidariamente durante tres años de las obligaciones laborales nacidas con anterioridad a la transmisión y que no hubieran sido satisfechas",
    supuesto := fun s => s.actoInterVivos && s.obligacionesPendientes &&
      s.diasDesdeTransmision ≤ 3 * anio,
    conducta := fun s => s.respuestaSolidaria },
  { id := "3.n2", modalidad := .obligacion, destinatario := "El cedente y el cesionario",
    texto := "también responderán solidariamente de las obligaciones nacidas con posterioridad a la transmisión, cuando la cesión fuese declarada delito",
    supuesto := fun s => s.cesionDelictiva,
    conducta := fun s => s.respuestaSolidariaPosterior },
  -- a4
  { id := "4.n1", modalidad := .efecto,
    texto := "las relaciones laborales de los trabajadores afectados por la sucesión seguirán rigiéndose por el convenio colectivo que en el momento de la transmisión fuere de aplicación",
    supuesto := fun s => sucesion s L && s.trabajadoresAfectados,
    conducta := fun s => s.convenioOrigenAplicado },
  { id := "4.n2", modalidad := .permiso, excepcionDe := ["4.n1"],
    destinatario := "el cesionario y los representantes de los trabajadores",
    texto := "Salvo pacto en contrario, establecido mediante acuerdo de empresa entre el cesionario y los representantes de los trabajadores una vez consumada la sucesión",
    supuesto := fun s => sucesion s L && s.pactoEnContrario,
    conducta := fun s => s.pactoEnContrario },
  { id := "4.n3", modalidad := .efecto,
    texto := "Esta aplicación se mantendrá hasta la fecha de expiración del convenio colectivo de origen o hasta la entrada en vigor de otro convenio colectivo nuevo que resulte aplicable a la entidad económica transmitida",
    supuesto := fun s => sucesion s L && s.convenioOrigenAplicado &&
      !s.convenioExpirado && !s.convenioNuevoAplicable,
    conducta := fun s => s.convenioOrigenAplicado },
  -- a5
  { id := "5.n1", modalidad := .efecto, destinatario := "los representantes legales de los trabajadores",
    texto := "el cambio de titularidad del empresario no extinguirá por sí mismo el mandato de los representantes legales de los trabajadores",
    supuesto := fun s => s.conservaAutonomia && s.cambioTitularidad,
    conducta := fun s => !s.mandatoExtinguido },
  { id := "5.n2", modalidad := .efecto, destinatario := "los representantes legales de los trabajadores",
    texto := "seguirán ejerciendo sus funciones en los mismos términos y bajo las mismas condiciones que regían con anterioridad",
    supuesto := fun s => s.conservaAutonomia && s.cambioTitularidad && !s.mandatoExtinguido,
    conducta := fun s => s.siguenEjerciendoFunciones },
  -- a6
  -- NO FORMALIZADO: los cuatro extremos a)–d) se agrupan en un único hecho
  -- `informacionFacilitada` (fecha, motivos, consecuencias y medidas).
  { id := "6.n1", modalidad := .obligacion, destinatario := "El cedente y el cesionario",
    texto := "deberán informar a los representantes legales de sus trabajadores respectivos afectados por el cambio de titularidad",
    supuesto := fun s => s.cambioTitularidad && s.hayRepresentantesLegales && s.trabajadoresAfectados,
    conducta := fun s => s.informacionFacilitada },
  -- a7
  { id := "7.n1", modalidad := .obligacion, destinatario := "el cedente y el cesionario",
    texto := "el cedente y el cesionario deberán facilitar la información mencionada en el apartado anterior a los trabajadores que pudieren resultar afectados por la transmisión",
    supuesto := fun s => s.cambioTitularidad && !s.hayRepresentantesLegales &&
      (s.trabajadoresAfectados || (L.pudierenAfectados && s.trabajadoresPosiblementeAfectados)),
    conducta := fun s => s.informacionFacilitada },
  -- a8
  { id := "8.n1", modalidad := .obligacion, destinatario := "El cedente",
    texto := "El cedente vendrá obligado a facilitar la información mencionada en los apartados anteriores con la suficiente antelación, antes de la realización de la transmisión",
    supuesto := fun s => s.cambioTitularidad,
    conducta := fun s => s.informacionAntesDeTransmision &&
      (!L.antelacionEstricta || s.diasAntelacion ≥ 30) },
  { id := "8.n2", modalidad := .obligacion, destinatario := "El cesionario",
    texto := "El cesionario estará obligado a comunicar estas informaciones con la suficiente antelación y, en todo caso, antes de que sus trabajadores se vean afectados en sus condiciones de empleo y de trabajo por la transmisión",
    supuesto := fun s => s.cambioTitularidad,
    conducta := fun s => s.comunicacionAntesDeAfectar &&
      (!L.antelacionEstricta || s.diasAntelacion ≥ 30) },
  { id := "8.n3", modalidad := .obligacion, destinatario := "el cedente y el cesionario",
    texto := "En los supuestos de fusión y escisión de sociedades, el cedente y el cesionario habrán de proporcionar la indicada información, en todo caso, al tiempo de publicarse la convocatoria de las juntas generales",
    supuesto := fun s => s.fusionOEscision && s.cambioTitularidad,
    conducta := fun s => s.informacionEnConvocatoria },
  -- a9
  { id := "9.n1", modalidad := .obligacion, destinatario := "El cedente o el cesionario",
    texto := "vendrá obligado a iniciar un periodo de consultas con los representantes legales de los trabajadores sobre las medidas previstas y sus consecuencias para los trabajadores",
    supuesto := fun s => s.cambioTitularidad && s.medidasLaboralesPrevistas && s.hayRepresentantesLegales,
    conducta := fun s => s.periodoConsultasIniciado },
  { id := "9.n2", modalidad := .obligacion,
    texto := "Dicho periodo de consultas habrá de celebrarse con la suficiente antelación, antes de que las medidas se lleven a efecto",
    supuesto := fun s => s.medidasLaboralesPrevistas && s.periodoConsultasIniciado,
    conducta := fun s => s.consultasAntesDeMedidas &&
      (!L.antelacionEstricta || s.diasAntelacion ≥ 30) },
  { id := "9.n3", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes deberán negociar de buena fe, con vistas a la consecución de un acuerdo",
    supuesto := fun s => s.periodoConsultasIniciado,
    conducta := fun s => s.negociacionRealizada && (s.negociacionLeal || !L.buenaFe) },
  -- ref: ET art. 40.2 y ET art. 41.4
  { id := "9.n4", modalidad := .obligacion,
    texto := "el procedimiento del periodo de consultas al que se refiere el párrafo anterior se ajustará a lo establecido en los artículos 40.2 y 41.4",
    supuesto := fun s => s.medidasLaboralesPrevistas &&
      (s.trasladosColectivos || (s.modificacionCondicionesColectiva && L.sustancial)),
    conducta := fun s => s.ajusteProcedimiento },
  -- a10
  { id := "10.n1", modalidad := .efecto,
    texto := "Las obligaciones de información y consulta establecidas en este artículo se aplicarán con independencia de que la decisión relativa a la transmisión haya sido adoptada por los empresarios cedente y cesionario o por las empresas que ejerzan el control sobre ellos",
    supuesto := fun s => s.cambioTitularidad && s.decisionAdoptadaPorControlante,
    conducta := fun s => s.obligacionesExigibles },
  { id := "10.n2", modalidad := .prohibicion,
    texto := "no podrá ser tomada en consideración a tal efecto",
    supuesto := fun s => s.justificacionInvocada,
    conducta := fun s => s.justificacionTomadaEnConsideracion }
]

/-! ## Veredictos -/

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun L => conforme (normas L) s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any (fun n => n.id == id && aplica (normas L) n s)

/-! ## Casos de prueba -/

-- Apartado 1
example : veredictoEfecto "1.n1" { cambioTitularidad := true } = .robusto := by decide +kernel
example : veredictoEfecto "1.n2" { cambioTitularidad := true, subrogacionRealizada := true } = .robusto := by decide +kernel
example : veredictoEfecto "1.n1" { cambioTitularidad := true, relacionExtinguida := true } = .contradictorio := by decide +kernel

-- Apartado 2
example : veredictoAplica "2.n1" { cambioTitularidad := true, entidadEconomica := true, mediosOrganizados := true, actividadAccesoria := false } = .robusto := by decide +kernel
example : veredictoAplica "2.n1" { cambioTitularidad := true, entidadEconomica := true, mediosOrganizados := true, actividadAccesoria := true } = .interpretativo := by decide +kernel
example : veredictoAplica "2.n1" { cambioTitularidad := true, entidadEconomica := false } = .contradictorio := by decide +kernel

-- Apartado 3
example : veredictoConforme { actoInterVivos := true, obligacionesPendientes := true, diasDesdeTransmision := 100 } = .contradictorio := by decide +kernel
example : veredictoConforme { actoInterVivos := true, obligacionesPendientes := true, diasDesdeTransmision := 100, respuestaSolidaria := true } = .robusto := by decide +kernel
example : veredictoConforme { cesionDelictiva := true } = .contradictorio := by decide +kernel

-- Apartado 4
example : veredictoEfecto "4.n1" { cambioTitularidad := true, entidadEconomica := true, mediosOrganizados := true, trabajadoresAfectados := true, convenioOrigenAplicado := true } = .robusto := by decide +kernel
example : veredictoEfecto "4.n1" { cambioTitularidad := true, entidadEconomica := true, mediosOrganizados := true, trabajadoresAfectados := true, convenioOrigenAplicado := true, pactoEnContrario := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "4.n3" { cambioTitularidad := true, entidadEconomica := true, mediosOrganizados := true, convenioOrigenAplicado := true, convenioNuevoAplicable := true } = .contradictorio := by decide +kernel

-- Apartado 5
example : veredictoEfecto "5.n1" { conservaAutonomia := true, cambioTitularidad := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n1" { conservaAutonomia := true, cambioTitularidad := true, mandatoExtinguido := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "5.n2" { conservaAutonomia := true, cambioTitularidad := true, siguenEjerciendoFunciones := true } = .robusto := by decide +kernel

-- Apartado 6
example : veredictoConforme { cambioTitularidad := true, trabajadoresAfectados := true, informacionFacilitada := false } = .contradictorio := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, trabajadoresAfectados := true } = .robusto := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, hayRepresentantesLegales := false, trabajadoresAfectados := true } = .robusto := by decide +kernel

-- Apartado 7
example : veredictoConforme { cambioTitularidad := true, hayRepresentantesLegales := false, trabajadoresPosiblementeAfectados := true, informacionFacilitada := false } = .interpretativo := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, hayRepresentantesLegales := false, trabajadoresAfectados := true, informacionFacilitada := false } = .contradictorio := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, hayRepresentantesLegales := false, trabajadoresAfectados := true, informacionFacilitada := true } = .robusto := by decide +kernel

-- Apartado 8
example : veredictoConforme { cambioTitularidad := true, diasAntelacion := 10 } = .interpretativo := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, comunicacionAntesDeAfectar := false } = .contradictorio := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, fusionOEscision := true, informacionEnConvocatoria := true } = .robusto := by decide +kernel

-- Apartado 9
example : veredictoConforme { cambioTitularidad := true, medidasLaboralesPrevistas := true, hayRepresentantesLegales := true } = .contradictorio := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, medidasLaboralesPrevistas := true, hayRepresentantesLegales := true, periodoConsultasIniciado := true, negociacionRealizada := true, negociacionLeal := false, consultasAntesDeMedidas := true, diasAntelacion := 30, ajusteProcedimiento := true } = .interpretativo := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, medidasLaboralesPrevistas := true, hayRepresentantesLegales := true, periodoConsultasIniciado := true, negociacionRealizada := true, negociacionLeal := true, consultasAntesDeMedidas := true, diasAntelacion := 30, ajusteProcedimiento := true } = .robusto := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, medidasLaboralesPrevistas := true, hayRepresentantesLegales := true, periodoConsultasIniciado := true, negociacionRealizada := true, negociacionLeal := true, consultasAntesDeMedidas := true, diasAntelacion := 30, ajusteProcedimiento := false, modificacionCondicionesColectiva := true } = .interpretativo := by decide +kernel

-- Apartado 10
example : veredictoEfecto "10.n1" { cambioTitularidad := true, decisionAdoptadaPorControlante := true, obligacionesExigibles := true } = .robusto := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, justificacionInvocada := true, justificacionTomadaEnConsideracion := true } = .contradictorio := by decide +kernel
example : veredictoConforme { cambioTitularidad := true, justificacionInvocada := true, justificacionTomadaEnConsideracion := false } = .robusto := by decide +kernel

end ET.A44
