import LexBOE
/-!
# ET art. 82 — Concepto y eficacia de los convenios colectivos

Modelado:
* Duraciones en días; los «trimestres» y el «año» se capturan mediante `Bool` de hechos.
* Cada término abierto («en casos tales como», «entre otros», «con exactitud»,
  «de manera efectiva», «con las debidas garantías…») es un `Bool` de `Lectura`;
  los veredictos cuantifican sobre ellos.
* Las materias a)–g) del apartado 3 son el ámbito de la inaplicación, no normas
  independientes; se mencionan en comentario.
-- ref: ET art. 87.1, 41.4, 39, 83, 91
-/

namespace ET.A82
open LexBOE

/-- Hechos de una situación relativa a convenios colectivos e inaplicación. -/
structure Caso where
  -- 3.n1
  convenioRegulado : Bool := true
  dentroAmbito : Bool := true
  cumpleConvenio : Bool := true
  -- 3.n2
  causasConcurran : Bool := false
  acuerdoEmpresaRepresentantes : Bool := false
  periodoConsultas : Bool := false
  inaplicaCondiciones : Bool := false
  -- 3.n3, 3.n4
  situacionEconomicaNegativa : Bool := false
  perdidasActualesOPrevistas : Bool := false
  disminucionPersistenteIngresos : Bool := false
  casoEconomicoNoListado : Bool := false
  ingresosInferioresDosTrimestres : Bool := false
  -- 3.n5, 3.n6, 3.n7
  causaTécnicas : Bool := false
  cambioTecnicoNoListado : Bool := false
  causaOrganizativas : Bool := false
  cambioOrganizativoNoListado : Bool := false
  causaProductivas : Bool := false
  cambioProductivoNoListado : Bool := false
  -- 3.n8
  procedimientoConsultas : Bool := false
  intervienenSujetosCorrectos : Bool := true
  -- 3.n9, 3.n10
  periodoConsultasAcuerdo : Bool := false
  impugnaAcuerdo : Bool := false
  motivoPrevistoImpugnacion : Bool := false
  -- 3.n11–3.n14
  acuerdoInaplicacion : Bool := false
  determinaNuevasCondiciones : Bool := false
  determinacionMinuciosa : Bool := false
  duracionAcuerdo : Nat := 0          -- días
  nuevoConvenioEn : Nat := 0          -- día en que resulta aplicable un nuevo convenio; 0 = ninguno
  incumpleDiscriminacionGenero : Bool := false
  notificaComisionParitaria : Bool := false
  -- 3.n15, 3.n16
  desacuerdoPeriodoConsultas : Bool := false
  someteDiscrepanciaComision : Bool := false
  comisionPronunciada : Bool := false
  comisionPronunciaEn : Nat := 0      -- días desde el planteamiento
  -- 3.n17–3.n19
  debeRecurrirProcedimientos : Bool := false
  recurrenteProcedimientos : Bool := false
  solucionEfectivaHecha : Bool := false
  arbitrajeVinculante : Bool := false
  recurrenteLaudo : Bool := false
  motivoArt91Laudo : Bool := false
  -- 3.n20–3.n24
  sinAcuerdoYSinProcedimientos : Bool := false
  someteAOrganos : Bool := false
  masDeUnaComunidad : Bool := false
  decisionAdoptada : Bool := false
  garantiasDadas : Bool := false
  organoDicta : Bool := false
  organoDictaEn : Nat := 0            -- días desde el sometimiento
  recurrenteDecision : Bool := false
  motivoArt91Decision : Bool := false
  -- 3.n25
  finalizaConInaplicacion : Bool := false
  comunicaAutoridadLaboral : Bool := false
  -- 4
  convenioSucedeAnterior : Bool := false
  disponeDerechos : Bool := false
  aplicaNuevoConvenioIntegramente : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición textual. -/
structure Lectura where
  /-- a3 «en casos tales como»: ¿las situaciones económicas enumeradas son
  ejemplificativas (true) o taxativas (false)? -/
  casosTalesComo : Bool
  /-- a3 «entre otros» (causas técnicas). -/
  ejemplificativasTecnicas : Bool
  /-- a3 «entre otros» (causas organizativas). -/
  ejemplificativasOrganizativas : Bool
  /-- a3 «entre otros» (causas productivas). -/
  ejemplificativasProductivas : Bool
  /-- a3 «con exactitud»: lectura estricta (true) o laxa (false). -/
  exactitudEstricta : Bool
  /-- a3 «de manera efectiva»: lectura estricta (true) o laxa (false). -/
  solucionEfectiva : Bool
  /-- a3 «con las debidas garantías para asegurar su imparcialidad». -/
  garantiasImparcialidad : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].flatMap fun f =>
        [true, false].map fun g => ⟨a, b, c, d, e, f, g⟩

def normas (L : Lectura) : Normas Caso := [
  -- 1
  { id := "1.n1", modalidad := .definicion,
    texto := "constituyen la expresión del acuerdo libremente adoptado por ellos en virtud de su autonomía colectiva",
    supuesto := fun s => s.convenioRegulado, conducta := fun _ => true },
  -- 2
  { id := "2.n1", modalidad := .permiso, destinatario := "los trabajadores y empresarios",
    texto := "los trabajadores y empresarios regulan las condiciones de trabajo y de productividad",
    supuesto := fun s => s.convenioRegulado, conducta := fun _ => true },
  { id := "2.n2", modalidad := .permiso, destinatario := "los trabajadores y empresarios",
    texto := "Igualmente podrán regular la paz laboral a través de las obligaciones que se pacten",
    supuesto := fun s => s.convenioRegulado, conducta := fun _ => true },
  -- 3
  { id := "3.n1", modalidad := .obligacion,
    destinatario := "todos los empresarios y trabajadores incluidos dentro de su ámbito de aplicación",
    texto := "Los convenios colectivos regulados por esta ley obligan a todos los empresarios y trabajadores incluidos dentro de su ámbito de aplicación y durante todo el tiempo de su vigencia",
    supuesto := fun s => s.convenioRegulado && s.dentroAmbito,
    conducta := fun s => s.cumpleConvenio },
  -- «Sin perjuicio de lo anterior …» excepciona la obligación general de cumplimiento.
  { id := "3.n2", modalidad := .permiso, excepcionDe := ["3.n1"],
    destinatario := "la empresa y los representantes de los trabajadores",
    texto := "se podrá proceder, previo desarrollo de un periodo de consultas en los términos del artículo 41.4, a inaplicar en la empresa las condiciones de trabajo previstas en el convenio colectivo aplicable",
    supuesto := fun s => s.causasConcurran && s.acuerdoEmpresaRepresentantes && s.periodoConsultas,
    conducta := fun _ => true },
  { id := "3.n3", modalidad := .definicion,
    texto := "Se entiende que concurren causas económicas cuando de los resultados de la empresa se desprenda una situación económica negativa, en casos tales como la existencia de pérdidas actuales o previstas, o la disminución persistente de su nivel de ingresos ordinarios o ventas",
    supuesto := fun s => s.situacionEconomicaNegativa &&
      (s.perdidasActualesOPrevistas || s.disminucionPersistenteIngresos ||
        (L.casosTalesComo && s.casoEconomicoNoListado)),
    conducta := fun _ => true },
  { id := "3.n4", modalidad := .definicion,
    texto := "se entenderá que la disminución es persistente si durante dos trimestres consecutivos el nivel de ingresos ordinarios o ventas de cada trimestre es inferior al registrado en el mismo trimestre del año anterior",
    supuesto := fun s => s.ingresosInferioresDosTrimestres, conducta := fun _ => true },
  { id := "3.n5", modalidad := .definicion,
    texto := "Se entiende que concurren causas técnicas cuando se produzcan cambios, entre otros, en el ámbito de los medios o instrumentos de producción",
    supuesto := fun s => s.causaTécnicas || (L.ejemplificativasTecnicas && s.cambioTecnicoNoListado),
    conducta := fun _ => true },
  { id := "3.n6", modalidad := .definicion,
    texto := "causas organizativas cuando se produzcan cambios, entre otros, en el ámbito de los sistemas y métodos de trabajo del personal o en el modo de organizar la producción",
    supuesto := fun s => s.causaOrganizativas ||
      (L.ejemplificativasOrganizativas && s.cambioOrganizativoNoListado),
    conducta := fun _ => true },
  { id := "3.n7", modalidad := .definicion,
    texto := "causas productivas cuando se produzcan cambios, entre otros, en la demanda de los productos o servicios que la empresa pretende colocar en el mercado",
    supuesto := fun s => s.causaProductivas ||
      (L.ejemplificativasProductivas && s.cambioProductivoNoListado),
    conducta := fun _ => true },
  { id := "3.n8", modalidad := .obligacion, destinatario := "los sujetos indicados en el artículo 41.4",
    texto := "La intervención como interlocutores ante la dirección de la empresa en el procedimiento de consultas corresponderá a los sujetos indicados en el artículo 41.4",
    supuesto := fun s => s.procedimientoConsultas,
    conducta := fun s => s.intervienenSujetosCorrectos },
  { id := "3.n9", modalidad := .efecto,
    texto := "se presumirá que concurren las causas justificativas a que alude el párrafo segundo",
    supuesto := fun s => s.periodoConsultasAcuerdo, conducta := fun _ => true },
  { id := "3.n10", modalidad := .prohibicion,
    texto := "solo podrá ser impugnado ante la jurisdicción social por la existencia de fraude, dolo, coacción o abuso de derecho en su conclusión",
    supuesto := fun s => s.periodoConsultasAcuerdo,
    conducta := fun s => s.impugnaAcuerdo && !s.motivoPrevistoImpugnacion },
  { id := "3.n11", modalidad := .obligacion,
    texto := "El acuerdo deberá determinar con exactitud las nuevas condiciones de trabajo aplicables en la empresa y su duración",
    supuesto := fun s => s.acuerdoInaplicacion,
    conducta := fun s => s.determinaNuevasCondiciones &&
      (!L.exactitudEstricta || s.determinacionMinuciosa) },
  { id := "3.n12", modalidad := .prohibicion,
    texto := "su duración, que no podrá prolongarse más allá del momento en que resulte aplicable un nuevo convenio en dicha empresa",
    supuesto := fun s => s.acuerdoInaplicacion && s.nuevoConvenioEn > 0,
    conducta := fun s => s.duracionAcuerdo > s.nuevoConvenioEn },
  { id := "3.n13", modalidad := .prohibicion,
    texto := "El acuerdo de inaplicación no podrá dar lugar al incumplimiento de las obligaciones establecidas en convenio relativas a la eliminación de las discriminaciones por razones de género",
    supuesto := fun s => s.acuerdoInaplicacion,
    conducta := fun s => s.incumpleDiscriminacionGenero },
  { id := "3.n14", modalidad := .obligacion,
    texto := "el acuerdo deberá ser notificado a la comisión paritaria del convenio colectivo",
    supuesto := fun s => s.acuerdoInaplicacion,
    conducta := fun s => s.notificaComisionParitaria },
  { id := "3.n15", modalidad := .permiso, destinatario := "cualquiera de las partes",
    texto := "cualquiera de las partes podrá someter la discrepancia a la comisión del convenio",
    supuesto := fun s => s.desacuerdoPeriodoConsultas, conducta := fun _ => true },
  { id := "3.n16", modalidad := .obligacion, destinatario := "la comisión del convenio",
    texto := "que dispondrá de un plazo máximo de siete días para pronunciarse, a contar desde que la discrepancia le fuera planteada",
    supuesto := fun s => s.desacuerdoPeriodoConsultas && s.someteDiscrepanciaComision,
    conducta := fun s => s.comisionPronunciada && s.comisionPronunciaEn ≤ 7 },
  { id := "3.n17", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes deberán recurrir a los procedimientos que se hayan establecido en los acuerdos interprofesionales de ámbito estatal o autonómico",
    supuesto := fun s => s.debeRecurrirProcedimientos,
    conducta := fun s => s.recurrenteProcedimientos &&
      (!L.solucionEfectiva || s.solucionEfectivaHecha) },
  { id := "3.n18", modalidad := .efecto,
    texto := "el laudo arbitral tendrá la misma eficacia que los acuerdos en periodo de consultas",
    supuesto := fun s => s.arbitrajeVinculante, conducta := fun _ => true },
  { id := "3.n19", modalidad := .prohibicion,
    texto := "solo será recurrible conforme al procedimiento y en base a los motivos establecidos en el artículo 91",
    supuesto := fun s => s.arbitrajeVinculante,
    conducta := fun s => s.recurrenteLaudo && !s.motivoArt91Laudo },
  { id := "3.n20", modalidad := .permiso, destinatario := "cualquiera de las partes",
    texto := "cualquiera de las partes podrá someter la solución de la misma a la Comisión Consultiva Nacional de Convenios Colectivos",
    supuesto := fun s => s.sinAcuerdoYSinProcedimientos, conducta := fun _ => true },
  { id := "3.n21", modalidad := .permiso,
    texto := "La decisión de estos órganos, que podrá ser adoptada en su propio seno o por un árbitro designado al efecto por ellos mismos con las debidas garantías para asegurar su imparcialidad",
    supuesto := fun s => s.someteAOrganos,
    conducta := fun s => s.decisionAdoptada &&
      (!L.garantiasImparcialidad || s.garantiasDadas) },
  { id := "3.n22", modalidad := .obligacion, destinatario := "estos órganos",
    texto := "habrá de dictarse en plazo no superior a veinticinco días a contar desde la fecha del sometimiento del conflicto ante dichos órganos",
    supuesto := fun s => s.someteAOrganos,
    conducta := fun s => s.organoDicta && s.organoDictaEn ≤ 25 },
  { id := "3.n23", modalidad := .efecto,
    texto := "Tal decisión tendrá la eficacia de los acuerdos alcanzados en periodo de consultas",
    supuesto := fun s => s.organoDicta, conducta := fun _ => true },
  { id := "3.n24", modalidad := .prohibicion,
    texto := "solo será recurrible conforme al procedimiento y en base a los motivos establecidos en el artículo 91",
    supuesto := fun s => s.organoDicta,
    conducta := fun s => s.recurrenteDecision && !s.motivoArt91Decision },
  { id := "3.n25", modalidad := .obligacion,
    texto := "El resultado de los procedimientos a que se refieren los párrafos anteriores que haya finalizado con la inaplicación de condiciones de trabajo deberá ser comunicado a la autoridad laboral a los solos efectos de depósito",
    supuesto := fun s => s.finalizaConInaplicacion,
    conducta := fun s => s.comunicaAutoridadLaboral },
  -- 4
  { id := "4.n1", modalidad := .permiso, destinatario := "El convenio colectivo",
    texto := "El convenio colectivo que sucede a uno anterior puede disponer sobre los derechos reconocidos en aquel",
    supuesto := fun s => s.convenioSucedeAnterior, conducta := fun _ => true },
  { id := "4.n2", modalidad := .efecto,
    texto := "se aplicará, íntegramente, lo regulado en el nuevo convenio",
    supuesto := fun s => s.convenioSucedeAnterior && s.disponeDerechos,
    conducta := fun s => s.aplicaNuevoConvenioIntegramente }
]

/-! ## Veredictos y casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun L => conforme (normas L) s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

-- Apartado 1
example : veredictoAplica "1.n1" { convenioRegulado := true } = .robusto := by decide +kernel
example : veredictoAplica "1.n1" { convenioRegulado := false } = .contradictorio := by decide +kernel
example : veredictoConforme { convenioRegulado := true } = .robusto := by decide +kernel

-- Apartado 2
example : veredictoAplica "2.n1" { convenioRegulado := true } = .robusto := by decide +kernel
example : veredictoAplica "2.n2" { convenioRegulado := true } = .robusto := by decide +kernel
example : veredictoConforme { convenioRegulado := true } = .robusto := by decide +kernel

-- Apartado 3: infracción de la obligación general de cumplimiento (3.n1)
example : veredictoConforme
    { convenioRegulado := true, dentroAmbito := true, cumpleConvenio := false }
    = .contradictorio := by decide +kernel

-- Apartado 3: efecto de presunción de causas (3.n9)
example : veredictoEfecto "3.n9" { periodoConsultasAcuerdo := true } = .robusto := by decide +kernel

-- Apartado 3: la obligación «con exactitud» (3.n11) depende de la lectura de «exactitud»
example : veredictoConforme
    { acuerdoInaplicacion := true, determinaNuevasCondiciones := true,
      determinacionMinuciosa := false, notificaComisionParitaria := true }
    = .interpretativo := by decide +kernel

-- Apartado 3: prohibición de prolongar más allá del nuevo convenio (3.n12)
example : veredictoConforme
    { acuerdoInaplicacion := true, nuevoConvenioEn := 100, duracionAcuerdo := 150,
      notificaComisionParitaria := true, determinaNuevasCondiciones := true,
      determinacionMinuciosa := true }
    = .contradictorio := by decide +kernel

-- Apartado 4: efecto de aplicación íntegra del nuevo convenio (4.n2)
example : veredictoEfecto "4.n2"
    { convenioSucedeAnterior := true, disponeDerechos := true,
      aplicaNuevoConvenioIntegramente := true }
    = .robusto := by decide +kernel

example : veredictoAplica "4.n1" { convenioSucedeAnterior := true } = .robusto := by decide +kernel

example : veredictoConforme
    { convenioSucedeAnterior := true, disponeDerechos := true,
      aplicaNuevoConvenioIntegramente := true }
    = .robusto := by decide +kernel

end ET.A82
