import LexBOE
/-!
# ET art. 47 — Reducción de jornada o suspensión del contrato por causas
económicas, técnicas, organizativas o de producción o derivadas de fuerza mayor.

Modelado:
* Duraciones en días; los trimestres se comparan vía ingresos (Nat), no se define `mes`.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las ficciones legales «se entiende que concurren…» se modelan como `efecto` (consecuencia
  jurídica automática de los hechos), no como `definicion`, para que sean comprobables.
* Artículo enorme: se formalizan las reglas deónticas y los efectos principales; el resto
  se omite con `-- NO FORMALIZADO:`.
-/

namespace ET.A47
open LexBOE

/-- Hechos de una situación del art. 47. -/
structure Caso where
  -- apartado 1
  expediente : Bool := false
  causaEconomica : Bool := false
  causaTecnica : Bool := false
  causaOrganizativa : Bool := false
  causaProductiva : Bool := false
  causaTemporal : Bool := false
  reduccionJornada : Bool := false
  suspensionContratos : Bool := false
  procedimientoSeguido : Bool := false
  -- apartado 2
  perdidasActualesOPrevistas : Bool := false
  ingresosT1 : Nat := 0
  ingresosT1Ant : Nat := 0
  ingresosT2 : Nat := 0
  ingresosT2Ant : Nat := 0
  cambioMediosProduccion : Bool := false
  cambioSistemasMetodos : Bool := false
  cambioDemanda : Bool := false
  -- apartado 3
  plantilla : Nat := 100
  comunicacionAutoridadLaboral : Bool := false
  aperturaSimultaneaConsultas : Bool := false
  duracionConsultas : Nat := 0
  comisionConstituidaPrevio : Bool := false
  diasHastaConstitucion : Nat := 0
  centroSinRepresentantes : Bool := false
  consultasFinalizadas : Bool := false
  decisionNotificada : Bool := false
  decisionComunicadaAutoridad : Bool := false
  decisionContemplaEfectosPosterior : Bool := false
  decisionSurtEfectos : Bool := false
  diasSinDecision : Nat := 0
  caducidad : Bool := false
  medidaDeclaradaInjustificada : Bool := false
  reanudacionContrato : Bool := false
  empresaPagaSalarios : Bool := false
  -- apartado 4
  propuestaProrroga : Bool := false
  duracionConsultasProrroga : Nat := 0
  decisionProrrogaComunicadaDias : Nat := 0
  prorrogaSurtEfectos : Bool := false
  -- apartado 5
  fuerzaMayorTemporal : Bool := false
  solicitudAutoridadLaboral : Bool := false
  mediosPruebaAportados : Bool := false
  fuerzaMayorConstatada : Bool := false
  informeITSSolicitado : Bool := false
  resolucionEnPlazo : Bool := false
  resolucionExpresa : Bool := false
  plazoResolucionVencido : Bool := false
  expedienteAutorizado : Bool := false
  fuerzaMayorMantiene : Bool := false
  nuevaAutoridadSolicitada : Bool := false
  -- apartado 6
  decisionAutoridadPublica : Bool := false
  imposibilidadAccesoDias : Nat := 0
  trabajoDistanciaPosible : Bool := false
  justificacionDocumental : Bool := false
  autorizacionDictada : Bool := false
  -- apartado 7
  porcentajeReduccion : Nat := 0
  periodoAplicacion : Bool := false
  horasExtraordinarias : Bool := false
  nuevasExternalizaciones : Bool := false
  nuevasContrataciones : Bool := false
  personasAfectadasNoPueden : Bool := false
  informacionPreviaExcepcion : Bool := false
  accionesFormativas : Bool := false
  incrementoCredito : Bool := false
  deriving Repr

/-- «la disminución es persistente» (a2): ingresos de dos trimestres consecutivos
inferiores a los del mismo trimestre del año anterior. -/
def disminucionPersistente (s : Caso) : Bool :=
  s.ingresosT1 < s.ingresosT1Ant && s.ingresosT2 < s.ingresosT2Ant

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a3 «las partes deberán negociar de buena fe»: ¿la negociación fue «de buena fe»? -/
  buenaFe : Bool
  /-- a6 c) «La autoridad laboral autorizará el expediente si se entienden justificadas las
  limitaciones o impedimento referidos»: ¿se entienden justificadas? -/
  justificadasLimitaciones : Bool
  /-- a7 a) «En la medida en que ello sea viable»: ¿es viable priorizar la reducción? -/
  viable : Bool
  /-- a7 d) «otras razones objetivas y justificadas»: ¿existen tales razones? -/
  razonesObjetivasJustificadas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .permiso, destinatario := "La empresa",
    texto := "La empresa podrá reducir temporalmente la jornada de trabajo de las personas trabajadoras o suspender temporalmente los contratos de trabajo",
    supuesto := fun s => s.expediente && (s.causaEconomica || s.causaTecnica || s.causaOrganizativa || s.causaProductiva) && s.causaTemporal,
    conducta := fun s => s.reduccionJornada || s.suspensionContratos },
  { id := "1.n2", modalidad := .obligacion, destinatario := "La empresa",
    texto := "con arreglo a lo previsto en este artículo y al procedimiento que se determine reglamentariamente",
    supuesto := fun s => s.expediente && (s.reduccionJornada || s.suspensionContratos),
    conducta := fun s => s.procedimientoSeguido },
  -- apartado 2 (ficciones legales, modeladas como efecto)
  { id := "2.n1", modalidad := .efecto,
    texto := "se entiende que concurren causas económicas cuando de los resultados de la empresa se desprenda una situación económica negativa",
    supuesto := fun s => s.perdidasActualesOPrevistas || disminucionPersistente s,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .efecto,
    texto := "se entenderá que la disminución es persistente si durante dos trimestres consecutivos el nivel de ingresos ordinarios o ventas de cada trimestre es inferior al registrado en el mismo trimestre del año anterior",
    supuesto := fun s => disminucionPersistente s,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .efecto,
    texto := "Se entiende que concurren causas técnicas cuando se produzcan cambios, entre otros, en el ámbito de los medios o instrumentos de producción",
    supuesto := fun s => s.cambioMediosProduccion,
    conducta := fun _ => true },
  { id := "2.n4", modalidad := .efecto,
    texto := "causas organizativas cuando se produzcan cambios, entre otros, en el ámbito de los sistemas y métodos de trabajo del personal o en el modo de organizar la producción",
    supuesto := fun s => s.cambioSistemasMetodos,
    conducta := fun _ => true },
  { id := "2.n5", modalidad := .efecto,
    texto := "causas productivas cuando se produzcan cambios, entre otros, en la demanda de los productos o servicios que la empresa pretende colocar en el mercado",
    supuesto := fun s => s.cambioDemanda,
    conducta := fun _ => true },
  -- apartado 3
  { id := "3.n1", modalidad := .obligacion, destinatario := "La empresa",
    texto := "se iniciará mediante comunicación a la autoridad laboral competente y la apertura simultánea de un periodo de consultas con la representación legal de las personas trabajadoras",
    supuesto := fun s => s.expediente && (s.reduccionJornada || s.suspensionContratos),
    conducta := fun s => s.comunicacionAutoridadLaboral && s.aperturaSimultaneaConsultas },
  { id := "3.n2", modalidad := .prohibicion,
    texto := "de duración no superior a quince días",
    supuesto := fun s => s.expediente && s.aperturaSimultaneaConsultas,
    conducta := fun s => s.duracionConsultas > 15 },
  { id := "3.n3", modalidad := .prohibicion,
    texto := "la duración del periodo de consultas no será superior a siete días",
    supuesto := fun s => s.expediente && s.plantilla < 50 && s.aperturaSimultaneaConsultas,
    conducta := fun s => s.duracionConsultas > 7 },
  { id := "3.n4", modalidad := .obligacion, destinatario := "La comisión representativa de las personas trabajadoras",
    texto := "La comisión representativa de las personas trabajadoras deberá quedar constituida con carácter previo a la comunicación empresarial de apertura del periodo de consultas",
    supuesto := fun s => s.expediente && (s.reduccionJornada || s.suspensionContratos),
    conducta := fun s => s.comisionConstituidaPrevio },
  { id := "3.n5", modalidad := .prohibicion,
    texto := "El plazo máximo para la constitución de la comisión representativa será de cinco días desde la fecha de la referida comunicación",
    supuesto := fun s => s.expediente && (s.reduccionJornada || s.suspensionContratos),
    conducta := fun s => s.diasHastaConstitucion > 5 },
  { id := "3.n6", modalidad := .prohibicion, excepcionDe := ["3.n5"],
    texto := "salvo que alguno de los centros de trabajo que vaya a estar afectado por el procedimiento no cuente con representantes legales de los trabajadores, en cuyo caso el plazo será de diez días",
    supuesto := fun s => s.expediente && s.centroSinRepresentantes,
    conducta := fun s => s.diasHastaConstitucion > 10 },
  { id := "3.n7", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes deberán negociar de buena fe, con vistas a la consecución de un acuerdo",
    supuesto := fun s => s.expediente && s.aperturaSimultaneaConsultas,
    conducta := fun _ => L.buenaFe },
  { id := "3.n8", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa notificará a las personas trabajadoras y a la autoridad laboral su decisión sobre la reducción de jornada o la suspensión de contratos",
    supuesto := fun s => s.expediente && s.consultasFinalizadas,
    conducta := fun s => s.decisionNotificada },
  { id := "3.n9", modalidad := .efecto,
    texto := "La decisión empresarial surtirá efectos a partir de la fecha de su comunicación a la autoridad laboral",
    supuesto := fun s => s.expediente && s.decisionComunicadaAutoridad && !s.decisionContemplaEfectosPosterior,
    conducta := fun s => s.decisionSurtEfectos },
  { id := "3.n10", modalidad := .efecto, excepcionDe := ["3.n9"],
    texto := "salvo que en ella se contemple una posterior",
    supuesto := fun s => s.expediente && s.decisionComunicadaAutoridad && s.decisionContemplaEfectosPosterior,
    conducta := fun _ => true },
  { id := "3.n11", modalidad := .efecto,
    texto := "se producirá la caducidad del procedimiento en los términos que reglamentariamente se establezcan",
    supuesto := fun s => s.expediente && s.consultasFinalizadas && s.diasSinDecision > 15,
    conducta := fun s => s.caducidad },
  { id := "3.n12", modalidad := .efecto, destinatario := "la jurisdicción social",
    texto := "la sentencia declarará la inmediata reanudación del contrato de trabajo",
    supuesto := fun s => s.expediente && s.medidaDeclaradaInjustificada,
    conducta := fun s => s.reanudacionContrato },
  { id := "3.n13", modalidad := .obligacion, destinatario := "la empresa",
    texto := "condenará a la empresa al pago de los salarios dejados de percibir por la persona trabajadora hasta la fecha de la reanudación del contrato",
    supuesto := fun s => s.expediente && s.medidaDeclaradaInjustificada,
    conducta := fun s => s.empresaPagaSalarios },
  -- apartado 4
  { id := "4.n1", modalidad := .permiso, destinatario := "la empresa",
    texto := "la empresa podrá comunicar a la representación de las personas trabajadoras con la que hubiera desarrollado el periodo de consultas una propuesta de prórroga de la medida",
    supuesto := fun s => s.expediente && (s.reduccionJornada || s.suspensionContratos),
    conducta := fun s => s.propuestaProrroga },
  { id := "4.n2", modalidad := .obligacion,
    texto := "La necesidad de esta prórroga deberá ser tratada en un periodo de consultas de duración máxima de cinco días",
    supuesto := fun s => s.expediente && s.propuestaProrroga,
    conducta := fun s => s.duracionConsultasProrroga ≤ 5 },
  { id := "4.n3", modalidad := .obligacion,
    texto := "la decisión empresarial será comunicada a la autoridad laboral en un plazo de siete días",
    supuesto := fun s => s.expediente && s.propuestaProrroga,
    conducta := fun s => s.decisionProrrogaComunicadaDias ≤ 7 },
  { id := "4.n4", modalidad := .efecto,
    texto := "surtiendo efectos desde el día siguiente a la finalización del periodo inicial de reducción de jornada o suspensión de la relación laboral",
    supuesto := fun s => s.expediente && s.propuestaProrroga,
    conducta := fun s => s.prorrogaSurtEfectos },
  -- apartado 5
  -- ref: ET art. 51.7
  { id := "5.n1", modalidad := .permiso, destinatario := "Las empresas",
    texto := "podrán aplicar la reducción de la jornada de trabajo o la suspensión de los contratos de trabajo",
    supuesto := fun s => s.fuerzaMayorTemporal,
    conducta := fun s => s.reduccionJornada || s.suspensionContratos },
  { id := "5.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "se iniciará mediante solicitud de la empresa dirigida a la autoridad laboral competente, acompañada de los medios de prueba que estime necesarios",
    supuesto := fun s => s.fuerzaMayorTemporal,
    conducta := fun s => s.solicitudAutoridadLaboral && s.mediosPruebaAportados },
  { id := "5.n3", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "deberá ser constatada por la autoridad laboral",
    supuesto := fun s => s.fuerzaMayorTemporal && s.solicitudAutoridadLaboral,
    conducta := fun s => s.fuerzaMayorConstatada },
  { id := "5.n4", modalidad := .obligacion, destinatario := "La autoridad laboral",
    texto := "La autoridad laboral solicitará informe preceptivo de la Inspección de Trabajo y Seguridad Social antes de dictar resolución",
    supuesto := fun s => s.fuerzaMayorTemporal && s.solicitudAutoridadLaboral,
    conducta := fun s => s.informeITSSolicitado },
  { id := "5.n5", modalidad := .obligacion,
    texto := "se dictará, previas las actuaciones e informes indispensables, en el plazo de cinco días desde la solicitud",
    supuesto := fun s => s.fuerzaMayorTemporal && s.solicitudAutoridadLaboral,
    conducta := fun s => s.resolucionEnPlazo },
  { id := "5.n6", modalidad := .efecto,
    texto := "se entenderá autorizado el expediente de regulación temporal de empleo",
    supuesto := fun s => s.fuerzaMayorTemporal && s.solicitudAutoridadLaboral && !s.resolucionExpresa && s.plazoResolucionVencido,
    conducta := fun s => s.expedienteAutorizado },
  { id := "5.n7", modalidad := .obligacion,
    texto := "se deberá solicitar una nueva autorización",
    supuesto := fun s => s.fuerzaMayorTemporal && s.fuerzaMayorMantiene,
    conducta := fun s => s.nuevaAutoridadSolicitada },
  -- apartado 6
  -- ref: ET art. 37.3.g
  { id := "6.n1", modalidad := .efecto,
    texto := "La fuerza mayor temporal podrá estar determinada por impedimentos o limitaciones en la actividad normalizada de la empresa que sean consecuencia de decisiones adoptadas por la autoridad pública competente",
    supuesto := fun s => s.decisionAutoridadPublica,
    conducta := fun _ => true },
  { id := "6.n2", modalidad := .efecto,
    texto := "También estará determinada por el mantenimiento, transcurridos los cuatro días previstos en el artículo 37.3.g), de la imposibilidad de acceder al centro de trabajo o a las vías de circulación necesarias para acudir al mismo",
    supuesto := fun s => s.imposibilidadAccesoDias ≥ 4,
    conducta := fun _ => true },
  { id := "6.n3", modalidad := .efecto, excepcionDe := ["6.n2"],
    texto := "salvo que sea posible el trabajo a distancia en los términos recogidos en dicho precepto",
    supuesto := fun s => s.trabajoDistanciaPosible,
    conducta := fun _ => true },
  { id := "6.n4", modalidad := .efecto, excepcionDe := ["5.n4"],
    texto := "La solicitud de informe por parte de la autoridad laboral a la Inspección de Trabajo y Seguridad Social no será preceptiva",
    supuesto := fun s => s.fuerzaMayorTemporal && (s.decisionAutoridadPublica || s.imposibilidadAccesoDias ≥ 4),
    conducta := fun _ => true },
  { id := "6.n5", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa deberá justificar, en la documentación remitida junto con la solicitud, la existencia de las concretas limitaciones o del impedimento a su actividad como consecuencia de la decisión de la autoridad competente",
    supuesto := fun s => s.fuerzaMayorTemporal && (s.decisionAutoridadPublica || s.imposibilidadAccesoDias ≥ 4),
    conducta := fun s => s.justificacionDocumental },
  { id := "6.n6", modalidad := .obligacion, destinatario := "La autoridad laboral",
    texto := "La autoridad laboral autorizará el expediente si se entienden justificadas las limitaciones o impedimento referidos",
    supuesto := fun s => s.fuerzaMayorTemporal && s.justificacionDocumental && L.justificadasLimitaciones,
    conducta := fun s => s.autorizacionDictada },
  -- apartado 7
  -- ref: disposición adicional vigesimoquinta; Ley 30/2015 art. 9.7
  { id := "7.n1", modalidad := .prohibicion,
    texto := "La reducción de jornada podrá ser de entre un diez y un setenta por ciento",
    supuesto := fun s => s.expediente && s.reduccionJornada,
    conducta := fun s => s.porcentajeReduccion < 10 || s.porcentajeReduccion > 70 },
  { id := "7.n2", modalidad := .obligacion,
    texto := "se priorizará la adopción de medidas de reducción de jornada frente a las de suspensión de contratos",
    supuesto := fun s => s.expediente && s.suspensionContratos && L.viable,
    conducta := fun s => s.reduccionJornada },
  { id := "7.n3", modalidad := .prohibicion,
    texto := "Dentro del periodo de aplicación del expediente no podrán realizarse horas extraordinarias, establecerse nuevas externalizaciones de actividad ni concertarse nuevas contrataciones laborales",
    supuesto := fun s => s.expediente && s.periodoAplicacion,
    conducta := fun s => s.horasExtraordinarias || s.nuevasExternalizaciones || s.nuevasContrataciones },
  { id := "7.n4", modalidad := .efecto, excepcionDe := ["7.n3"],
    texto := "Esta prohibición no resultará de aplicación en el supuesto en que las personas en suspensión contractual o reducción de jornada que presten servicios en el centro de trabajo afectado por nuevas contrataciones o externalizaciones no puedan, por formación, capacitación u otras razones objetivas y justificadas, desarrollar las funciones encomendadas a aquellas, previa información al respecto por parte de la empresa a la representación legal de las personas trabajadoras",
    supuesto := fun s => s.expediente && s.periodoAplicacion && (s.nuevasExternalizaciones || s.nuevasContrataciones) && s.personasAfectadasNoPueden && L.razonesObjetivasJustificadas && s.informacionPreviaExcepcion,
    conducta := fun _ => true },
  { id := "7.n5", modalidad := .derecho, destinatario := "Las empresas que desarrollen las acciones formativas a las que se refiere la disposición adicional vigesimoquinta",
    texto := "tendrán derecho a un incremento de crédito para la financiación de acciones en el ámbito de la formación programada",
    supuesto := fun s => s.accionesFormativas && s.expediente,
    conducta := fun s => s.incrementoCredito }
]

-- NO FORMALIZADO: a3, «La consulta se llevará a cabo en una única comisión negociadora…
-- quedará circunscrita a los centros afectados» y «La comisión negociadora estará integrada
-- por un máximo de trece miembros»: reglas de composición del órgano, sin conducta decidable.
-- NO FORMALIZADO: a3, «La intervención como interlocutores… artículo 41.4» (ref: ET art. 41.4).
-- NO FORMALIZADO: a3, informe de la Inspección en «quince días improrrogables» y su
-- incorporación al procedimiento.
-- NO FORMALIZADO: a3, presunción de concurrencia de causas al haber acuerdo y limitación de
-- impugnación a fraude/dolo/coacción/abuso.
-- NO FORMALIZADO: a3, sustitución del periodo de consultas por mediación o arbitraje.
-- NO FORMALIZADO: a3, impugnación por la entidad gestora («obtención indebida») y reclamación
-- de la persona trabajadora; conflicto colectivo (ref: ET art. 51.1).
-- NO FORMALIZADO: a5, «Este informe deberá pronunciarse sobre la concurrencia de la fuerza
-- mayor» y el límite «en su caso» de la resolución.
-- NO FORMALIZADO: a6, «las circunstancias del párrafo anterior no serán constitutivas de
-- fuerza mayor durante la duración del permiso del artículo 37.3.g)» (ref: ET art. 37.3.g).
-- NO FORMALIZADO: a7 b), comunicación automatizada del período, identificación y tipo de
-- medida (1.º, 2.º, 3.º).
-- NO FORMALIZADO: a7 c), desafectar/afectar personas trabajadoras.
-- NO FORMALIZADO: a7 e), beneficios de cotización (ref: LGSS, disp. add. 44.ª.10).
-- NO FORMALIZADO: a7 f), prestación (ref: LGSS art. 267).

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoInfringe (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

-- apartado 1
example : veredictoInfringe "1.n2" { expediente := true, reduccionJornada := true } = .robusto := by decide +kernel
example : veredictoInfringe "1.n2" { expediente := true, reduccionJornada := true, procedimientoSeguido := true } = .contradictorio := by decide +kernel
example : veredictoInfringe "1.n1" { expediente := true, causaEconomica := true, causaTemporal := true, reduccionJornada := true } = .contradictorio := by decide +kernel

-- apartado 2
example : veredictoEfecto "2.n1" { perdidasActualesOPrevistas := true } = .robusto := by decide +kernel
example : veredictoEfecto "2.n2" { ingresosT1 := 100, ingresosT1Ant := 200, ingresosT2 := 100, ingresosT2Ant := 200 } = .robusto := by decide +kernel
example : veredictoEfecto "2.n2" { ingresosT1 := 100, ingresosT1Ant := 200, ingresosT2 := 300, ingresosT2Ant := 200 } = .contradictorio := by decide +kernel

-- apartado 3
example : veredictoConforme
    { expediente := true, reduccionJornada := true, comunicacionAutoridadLaboral := true,
      aperturaSimultaneaConsultas := true, comisionConstituidaPrevio := true,
      procedimientoSeguido := true, porcentajeReduccion := 50 }
    = .interpretativo := by decide +kernel
example : veredictoEfecto "3.n9" { expediente := true, decisionComunicadaAutoridad := true, decisionSurtEfectos := true } = .robusto := by decide +kernel
example : veredictoInfringe "3.n5" { expediente := true, reduccionJornada := true, diasHastaConstitucion := 6 } = .robusto := by decide +kernel
example : veredictoInfringe "3.n5" { expediente := true, reduccionJornada := true, centroSinRepresentantes := true, diasHastaConstitucion := 8 } = .contradictorio := by decide +kernel
example : veredictoInfringe "3.n6" { expediente := true, centroSinRepresentantes := true, diasHastaConstitucion := 12 } = .robusto := by decide +kernel

-- apartado 4
example : veredictoInfringe "4.n2" { expediente := true, propuestaProrroga := true, duracionConsultasProrroga := 6 } = .robusto := by decide +kernel
example : veredictoInfringe "4.n3" { expediente := true, propuestaProrroga := true, decisionProrrogaComunicadaDias := 8 } = .robusto := by decide +kernel
example : veredictoEfecto "4.n4" { expediente := true, propuestaProrroga := true, prorrogaSurtEfectos := true } = .robusto := by decide +kernel

-- apartado 5
example : veredictoInfringe "5.n2" { fuerzaMayorTemporal := true } = .robusto := by decide +kernel
example : veredictoInfringe "5.n5" { fuerzaMayorTemporal := true, solicitudAutoridadLaboral := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n6" { fuerzaMayorTemporal := true, solicitudAutoridadLaboral := true, resolucionExpresa := false, plazoResolucionVencido := true, expedienteAutorizado := true } = .robusto := by decide +kernel
example : veredictoInfringe "5.n7" { fuerzaMayorTemporal := true, fuerzaMayorMantiene := true } = .robusto := by decide +kernel

-- apartado 6
example : veredictoEfecto "6.n1" { decisionAutoridadPublica := true } = .robusto := by decide +kernel
example : veredictoEfecto "6.n2" { imposibilidadAccesoDias := 4 } = .robusto := by decide +kernel
example : veredictoInfringe "6.n6" { fuerzaMayorTemporal := true, justificacionDocumental := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "6.n2" { imposibilidadAccesoDias := 5, trabajoDistanciaPosible := true } = .contradictorio := by decide +kernel

-- apartado 7
example : veredictoInfringe "7.n1" { expediente := true, reduccionJornada := true, porcentajeReduccion := 80 } = .robusto := by decide +kernel
example : veredictoInfringe "7.n3" { expediente := true, periodoAplicacion := true, horasExtraordinarias := true } = .robusto := by decide +kernel
example : veredictoInfringe "7.n2" { expediente := true, suspensionContratos := true, reduccionJornada := false } = .interpretativo := by decide +kernel
example : veredictoInfringe "7.n3" { expediente := true, periodoAplicacion := true, nuevasContrataciones := true, personasAfectadasNoPueden := true, informacionPreviaExcepcion := true } = .interpretativo := by decide +kernel

end ET.A47
