import LexBOE
/-!
# ET art. 15 — Duración del contrato de trabajo

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las reglas de los distintos apartados se identifican con «<apartado>.n<k>».
-/

namespace ET.A15
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de duración de contrato. -/
structure Caso where
  -- a1
  contratoDeterminado : Bool := false
  causaProduccion : Bool := false
  causaSustitucion : Bool := false
  especificacionPrecisa : Bool := false
  -- a2
  circunstanciasProduccion : Bool := false
  contratoProduccionOcasionales : Bool := false
  duracionContrato : Nat := 0          -- días
  duracionTotal : Nat := 0             -- días, con prórrogas
  convenioSectorial : Bool := false
  prorroga : Bool := false
  diasContratoProduccion : Nat := 0    -- días en el año natural
  sectorAgrarioAgroalimentario : Bool := false
  usoContinuado : Bool := false
  previsionTrasladada : Bool := false
  situacionesIdentificadas : Bool := false
  causaContratas : Bool := false
  contratasHabitual : Bool := false
  -- a3
  sustitucion : Bool := false
  nombreSustituida : Bool := false
  causaSustitucionEspecificada : Bool := false
  inicioAnticipado : Bool := false
  diasCoincidencia : Nat := 0
  jornadaReducida : Bool := false
  reduccionAmparada : Bool := false
  procesoSeleccion : Bool := false
  duracionSustitucion : Nat := 0
  plazoConvenio : Nat := 0             -- días, plazo inferior de convenio (a3.5)
  nuevoContratoMismoObjeto : Bool := false
  duracionSuperada : Bool := false
  -- a4
  incumplimiento : Bool := false
  sinAltaSeguridadSocial : Bool := false
  plazoPruebaTranscurrido : Bool := false
  -- a5
  diasContratados : Nat := 0
  numeroContratos : Nat := 0
  contratosProduccion : Bool := false
  sucesionSubrogacion : Bool := false
  puestoOcupadoDias : Nat := 0
  contratosProduccionPuesto : Bool := false
  -- a6
  contratoTemporal : Bool := false
  mismosDerechos : Bool := false
  derechoProporcional : Bool := false
  derechoPorAntiguedad : Bool := false
  computaMismosCriterios : Bool := false
  -- a7
  notificacion : Bool := false
  obligacionLegalCopia : Bool := false
  -- a8
  convenioColectivo : Bool := false
  planesReduccion : Bool := false
  criteriosGenerales : Bool := false
  porcentajesMaximos : Bool := false
  criteriosPreferencia : Bool := false
  medidasFormacion : Bool := false
  -- a9
  supuestosApartados45 : Bool := false
  documentoFacilitado : Bool := false
  informacionRLT : Bool := false
  solicitaCertificado : Bool := false
  limitesSobrepasados : Bool := false
  documentoEmitido : Bool := false
  conocimientoPuesto : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.3 «causa justificada de temporalidad» -/
  causaJustificada : Bool
  /-- a1.3 «con precisión» -/
  especificacionBastante : Bool
  /-- a2.1 «incremento ocasional e imprevisible de la actividad» -/
  incrementoOcasionalImprevisible : Bool
  /-- a2.10 «debidamente identificadas» -/
  identificacionDebidamente : Bool
  /-- a2.14 «actividad habitual u ordinaria» -/
  actividadHabitualOrdinaria : Bool
  /-- a3.5 «el plazo inferior recogido en convenio colectivo» -/
  plazoInferiorConvenio : Bool
  /-- a6.2 «en atención a su naturaleza» -/
  correspondeNaturaleza : Bool
  /-- a8.5 «acceso efectivo» -/
  accesoEfectivo : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a =>
    [true, false].flatMap fun b =>
    [true, false].flatMap fun c =>
    [true, false].flatMap fun d =>
    [true, false].flatMap fun e =>
    [true, false].flatMap fun f =>
    [true, false].flatMap fun g =>
    [true, false].map fun h => ⟨a, b, c, d, e, f, g, h⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .definicion,
    texto := "El contrato de trabajo se presume concertado por tiempo indefinido.",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "1.n2", modalidad := .prohibicion,
    texto := "El contrato de trabajo de duración determinada solo podrá celebrarse por circunstancias de la producción o por sustitución de persona trabajadora.",
    supuesto := fun s => s.contratoDeterminado,
    conducta := fun s => !(s.causaProduccion || s.causaSustitucion) },
  { id := "1.n3", modalidad := .obligacion,
    texto := "Para que se entienda que concurre causa justificada de temporalidad será necesario que se especifiquen con precisión en el contrato la causa habilitante de la contratación temporal, las circunstancias concretas que la justifican y su conexión con la duración prevista.",
    supuesto := fun s => s.contratoDeterminado && L.causaJustificada,
    conducta := fun s => s.especificacionPrecisa && L.especificacionBastante },
  -- a2
  { id := "2.n1", modalidad := .definicion,
    texto := "se entenderá por circunstancias de la producción el incremento ocasional e imprevisible de la actividad y las oscilaciones, que, aun tratándose de la actividad normal de la empresa, generan un desajuste temporal entre el empleo estable disponible y el que se requiere",
    supuesto := fun s => s.circunstanciasProduccion && L.incrementoOcasionalImprevisible,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .definicion,
    texto := "Entre las oscilaciones a que se refiere el párrafo anterior se entenderán incluidas aquellas que derivan de las vacaciones anuales",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "2.n3", modalidad := .prohibicion,
    texto := "su duración no podrá ser superior a seis meses",
    supuesto := fun s => s.circunstanciasProduccion && s.contratoDeterminado && !s.convenioSectorial,
    conducta := fun s => s.duracionContrato > 6 * mes },
  { id := "2.n4", modalidad := .prohibicion,
    texto := "Por convenio colectivo de ámbito sectorial se podrá ampliar la duración máxima del contrato hasta un año",
    supuesto := fun s => s.circunstanciasProduccion && s.contratoDeterminado && s.convenioSectorial,
    conducta := fun s => s.duracionContrato > 12 * mes },
  { id := "2.n5", modalidad := .permiso,
    texto := "podrá prorrogarse, mediante acuerdo de las partes, por una única vez",
    supuesto := fun s => s.circunstanciasProduccion && s.duracionContrato < (if s.convenioSectorial then 12 * mes else 6 * mes),
    conducta := fun s => s.prorroga },
  { id := "2.n6", modalidad := .prohibicion,
    texto := "sin que la duración total del contrato pueda exceder de dicha duración máxima",
    supuesto := fun s => s.prorroga && s.circunstanciasProduccion,
    conducta := fun s => s.duracionTotal > (if s.convenioSectorial then 12 * mes else 6 * mes) },
  { id := "2.n7", modalidad := .permiso, destinatario := "las empresas",
    texto := "las empresas podrán formalizar contratos por circunstancias de la producción para atender situaciones ocasionales, previsibles y que tengan una duración reducida y delimitada en los términos previstos en este párrafo, incluidas las campañas agrarias y agroalimentarias",
    supuesto := fun s => s.contratoProduccionOcasionales,
    conducta := fun _ => true },
  { id := "2.n8", modalidad := .prohibicion, destinatario := "Las empresas",
    texto := "Las empresas solo podrán utilizar este contrato un máximo de noventa días en el año natural",
    supuesto := fun s => s.contratoProduccionOcasionales && !s.sectorAgrarioAgroalimentario,
    conducta := fun s => s.diasContratoProduccion > 90 },
  { id := "2.n9", modalidad := .prohibicion, destinatario := "las empresas del sector agrario y agroalimentario",
    excepcionDe := ["2.n8"],
    texto := "a excepción de las empresas del sector agrario y agroalimentario que podrán utilizar un total de 120 días en el año natural",
    supuesto := fun s => s.contratoProduccionOcasionales && s.sectorAgrarioAgroalimentario,
    conducta := fun s => s.diasContratoProduccion > 120 },
  { id := "2.n10", modalidad := .obligacion,
    texto := "las concretas situaciones, que deberán estar debidamente identificadas en el contrato",
    supuesto := fun s => s.contratoProduccionOcasionales,
    conducta := fun s => s.situacionesIdentificadas && L.identificacionDebidamente },
  { id := "2.n11", modalidad := .prohibicion,
    texto := "Estos noventa días, o ciento veinte días en los supuestos de las explotaciones y empresas del sector agroalimentario, no podrán ser utilizados de manera continuada",
    supuesto := fun s => s.contratoProduccionOcasionales,
    conducta := fun s => s.usoContinuado },
  { id := "2.n12", modalidad := .obligacion, destinatario := "Las empresas",
    texto := "Las empresas, en el último trimestre de cada año, deberán trasladar a la representación legal de las personas trabajadoras una previsión anual de uso de estos contratos",
    supuesto := fun s => s.contratoProduccionOcasionales,
    conducta := fun s => s.previsionTrasladada },
  { id := "2.n13", modalidad := .definicion,
    texto := "Constituye causa para la celebración de este contrato en el sector agrícola, ganadero y forestal y la industria asociada a estos sectores, la cobertura de una o varias campañas de corta duración, con el límite anual de 120 jornadas reales",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "2.n14", modalidad := .prohibicion,
    texto := "No podrá identificarse como causa de este contrato la realización de los trabajos en el marco de contratas, subcontratas o concesiones administrativas que constituyan la actividad habitual u ordinaria de la empresa",
    supuesto := fun s => s.causaContratas && L.actividadHabitualOrdinaria,
    conducta := fun s => s.contratasHabitual },
  { id := "2.n15", modalidad := .permiso,
    excepcionDe := ["2.n14"],
    texto := "sin perjuicio de su celebración cuando concurran las circunstancias de la producción en los términos anteriores",
    supuesto := fun s => s.circunstanciasProduccion,
    conducta := fun _ => true },
  -- a3
  { id := "3.n1", modalidad := .permiso,
    texto := "Podrán celebrarse contratos de duración determinada para la sustitución de una persona trabajadora con derecho a reserva de puesto de trabajo, siempre que se especifique en el contrato el nombre de la persona sustituida y la causa de la sustitución",
    supuesto := fun s => s.sustitucion && s.nombreSustituida && s.causaSustitucionEspecificada,
    conducta := fun _ => true },
  { id := "3.n2", modalidad := .prohibicion,
    texto := "como máximo, durante quince días",
    supuesto := fun s => s.inicioAnticipado && s.sustitucion,
    conducta := fun s => s.diasCoincidencia > 15 },
  { id := "3.n3", modalidad := .permiso,
    texto := "el contrato de sustitución podrá concertarse para completar la jornada reducida por otra persona trabajadora, cuando dicha reducción se ampare en causas legalmente establecidas o reguladas en el convenio colectivo y se especifique en el contrato el nombre de la persona sustituida y la causa de la sustitución",
    supuesto := fun s => s.jornadaReducida && s.reduccionAmparada && s.nombreSustituida && s.causaSustitucionEspecificada,
    conducta := fun _ => true },
  { id := "3.n4", modalidad := .permiso,
    texto := "El contrato de sustitución podrá ser también celebrado para la cobertura temporal de un puesto de trabajo durante el proceso de selección o promoción para su cobertura definitiva mediante contrato fijo",
    supuesto := fun s => s.procesoSeleccion,
    conducta := fun _ => true },
  { id := "3.n5", modalidad := .prohibicion,
    texto := "sin que su duración pueda ser en este caso superior a tres meses, o el plazo inferior recogido en convenio colectivo",
    supuesto := fun s => s.procesoSeleccion && s.sustitucion,
    conducta := fun s => s.duracionSustitucion > (if L.plazoInferiorConvenio then s.plazoConvenio else 3 * mes) },
  { id := "3.n6", modalidad := .prohibicion,
    texto := "ni pueda celebrarse un nuevo contrato con el mismo objeto una vez superada dicha duración máxima",
    supuesto := fun s => s.nuevoContratoMismoObjeto,
    conducta := fun s => s.duracionSuperada },
  -- a4
  { id := "4.n1", modalidad := .efecto, destinatario := "Las personas contratadas",
    texto := "Las personas contratadas incumpliendo lo establecido en este artículo adquirirán la condición de fijas.",
    supuesto := fun s => s.incumplimiento, conducta := fun _ => true },
  { id := "4.n2", modalidad := .efecto, destinatario := "las personas trabajadoras temporales",
    texto := "También adquirirán la condición de fijas las personas trabajadoras temporales que no hubieran sido dadas de alta en la Seguridad Social una vez transcurrido un plazo igual al que legalmente se hubiera podido fijar para el periodo de prueba.",
    supuesto := fun s => s.sinAltaSeguridadSocial && s.plazoPruebaTranscurrido, conducta := fun _ => true },
  -- a5
  { id := "5.n1", modalidad := .efecto,
    texto := "adquirirán la condición de personas trabajadoras fijas",
    supuesto := fun s => s.diasContratados > 18 * mes && s.numeroContratos >= 2 && s.contratosProduccion,
    conducta := fun _ => true },
  { id := "5.n2", modalidad := .efecto,
    texto := "Esta previsión también será de aplicación cuando se produzcan supuestos de sucesión o subrogación empresarial conforme a lo dispuesto legal o convencionalmente.",
    supuesto := fun s => s.sucesionSubrogacion && s.diasContratados > 18 * mes && s.numeroContratos >= 2 && s.contratosProduccion,
    conducta := fun _ => true },
  { id := "5.n3", modalidad := .efecto,
    texto := "adquirirá la condición de fija la persona que ocupe un puesto de trabajo que haya estado ocupado con o sin solución de continuidad, durante más de dieciocho meses en un periodo de veinticuatro meses mediante contratos por circunstancias de la producción, incluidos los contratos de puesta a disposición realizados con empresas de trabajo temporal.",
    supuesto := fun s => s.puestoOcupadoDias > 18 * mes && s.contratosProduccionPuesto,
    conducta := fun _ => true },
  -- a6
  { id := "6.n1", modalidad := .derecho, destinatario := "Las personas con contratos temporales y de duración determinada",
    texto := "Las personas con contratos temporales y de duración determinada tendrán los mismos derechos que las personas con contratos de duración indefinida",
    supuesto := fun s => s.contratoTemporal, conducta := fun s => s.mismosDerechos },
  { id := "6.n2", modalidad := .efecto,
    texto := "tales derechos serán reconocidos en las disposiciones legales y reglamentarias y en los convenios colectivos de manera proporcional, en función del tiempo trabajado",
    supuesto := fun s => s.contratoTemporal && L.correspondeNaturaleza,
    conducta := fun s => s.derechoProporcional },
  { id := "6.n3", modalidad := .obligacion,
    texto := "esta deberá computarse según los mismos criterios para todas las personas trabajadoras, cualquiera que sea su modalidad de contratación",
    supuesto := fun s => s.derechoPorAntiguedad,
    conducta := fun s => s.computaMismosCriterios },
  -- a7
  { id := "7.n1", modalidad := .obligacion, destinatario := "Las empresas",
    texto := "Las empresas habrán de notificar, asimismo a la representación legal de las personas trabajadoras los contratos realizados de acuerdo con las modalidades de contratación por tiempo determinado previstas en este artículo, cuando no exista obligación legal de entregar copia básica de los mismos.",
    supuesto := fun s => s.contratoDeterminado && !s.obligacionLegalCopia,
    conducta := fun s => s.notificacion },
  -- a8
  { id := "8.n1", modalidad := .permiso, destinatario := "Los convenios colectivos",
    texto := "Los convenios colectivos podrán establecer planes de reducción de la temporalidad",
    supuesto := fun s => s.convenioColectivo, conducta := fun s => s.planesReduccion },
  { id := "8.n2", modalidad := .permiso, destinatario := "los convenios colectivos",
    texto := "fijar criterios generales relativos a la adecuada relación entre el volumen de la contratación de carácter temporal y la plantilla total de la empresa, criterios objetivos de conversión de los contratos de duración determinada o temporales en indefinidos",
    supuesto := fun s => s.convenioColectivo, conducta := fun s => s.criteriosGenerales },
  { id := "8.n3", modalidad := .permiso, destinatario := "los convenios colectivos",
    texto := "fijar porcentajes máximos de temporalidad y las consecuencias derivadas del incumplimiento de los mismos",
    supuesto := fun s => s.convenioColectivo, conducta := fun s => s.porcentajesMaximos },
  { id := "8.n4", modalidad := .permiso, destinatario := "los convenios colectivos",
    texto := "los convenios colectivos podrán establecer criterios de preferencia entre las personas con contratos de duración determinada o temporales, incluidas las personas puestas a disposición",
    supuesto := fun s => s.convenioColectivo, conducta := fun s => s.criteriosPreferencia },
  { id := "8.n5", modalidad := .obligacion, destinatario := "Los convenios colectivos",
    texto := "Los convenios colectivos establecerán medidas para facilitar el acceso efectivo de estas personas trabajadoras a las acciones incluidas en el sistema de formación profesional para el empleo, a fin de mejorar su cualificación y favorecer su progresión y movilidad profesionales.",
    supuesto := fun s => s.convenioColectivo,
    conducta := fun s => s.medidasFormacion && L.accesoEfectivo },
  -- a9
  { id := "9.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa deberá facilitar por escrito a la persona trabajadora, en los diez días siguientes al cumplimiento de los plazos indicados, un documento justificativo sobre su nueva condición de persona trabajadora fija de la empresa",
    supuesto := fun s => s.supuestosApartados45, conducta := fun s => s.documentoFacilitado },
  { id := "9.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "debiendo informar a la representación legal de los trabajadores sobre dicha circunstancia",
    supuesto := fun s => s.supuestosApartados45, conducta := fun s => s.informacionRLT },
  { id := "9.n3", modalidad := .permiso, destinatario := "la persona trabajadora",
    texto := "la persona trabajadora podrá solicitar, por escrito al servicio público de empleo correspondiente un certificado de los contratos de duración determinada o temporales celebrados, a los efectos de poder acreditar su condición de persona trabajadora fija en la empresa",
    supuesto := fun _ => true, conducta := fun s => s.solicitaCertificado },
  { id := "9.n4", modalidad := .obligacion, destinatario := "El Servicio Público de Empleo",
    texto := "El Servicio Público de Empleo emitirá dicho documento y lo pondrá en conocimiento de la empresa en la que la persona trabajadora preste sus servicios y de la Inspección de Trabajo y Seguridad Social, si advirtiera que se han sobrepasado los límites máximos temporales establecidos.",
    supuesto := fun s => s.limitesSobrepasados,
    conducta := fun s => s.documentoEmitido && s.conocimientoPuesto }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- a1
example : veredictoConforme { contratoDeterminado := true } = .contradictorio := by decide +kernel

/-- Contrato por circunstancias de la producción, notificado (a7): la única infracción
posible (1.n3) depende de si hay «causa justificada». -/
example : veredictoConforme { contratoDeterminado := true, causaProduccion := true, notificacion := true } = .interpretativo := by decide +kernel

example : veredictoConforme { contratoDeterminado := false } = .robusto := by decide +kernel

-- a2
example : veredictoConforme { circunstanciasProduccion := true, contratoDeterminado := true, duracionContrato := 7 * mes } = .contradictorio := by decide +kernel

/-- Circunstancias de la producción con 5 meses (dentro del máximo de 6): la conformidad
sólo depende de la «causa justificada» (1.n3). -/
example : veredictoConforme { circunstanciasProduccion := true, contratoDeterminado := true, causaProduccion := true, notificacion := true, duracionContrato := 5 * mes } = .interpretativo := by decide +kernel

example : veredictoConforme { contratoProduccionOcasionales := true, diasContratoProduccion := 95 } = .contradictorio := by decide +kernel

example : veredictoConforme { causaContratas := true, contratasHabitual := true } = .interpretativo := by decide +kernel

-- a3
example : veredictoConforme { inicioAnticipado := true, sustitucion := true, diasCoincidencia := 20 } = .contradictorio := by decide +kernel

example : veredictoConforme { procesoSeleccion := true, sustitucion := true, duracionSustitucion := 4 * mes } = .contradictorio := by decide +kernel

example : veredictoConforme { nuevoContratoMismoObjeto := true, duracionSuperada := true } = .contradictorio := by decide +kernel

example : veredictoConforme { inicioAnticipado := true, sustitucion := true, diasCoincidencia := 10 } = .robusto := by decide +kernel

-- a4
example : veredictoEfecto "4.n1" { incumplimiento := true } = .robusto := by decide +kernel

example : veredictoEfecto "4.n2" { sinAltaSeguridadSocial := true, plazoPruebaTranscurrido := true } = .robusto := by decide +kernel

example : veredictoEfecto "4.n1" { incumplimiento := false } = .contradictorio := by decide +kernel

-- a5
example : veredictoEfecto "5.n1" { diasContratados := 19 * mes, numeroContratos := 2, contratosProduccion := true } = .robusto := by decide +kernel

example : veredictoEfecto "5.n2" { sucesionSubrogacion := true, diasContratados := 19 * mes, numeroContratos := 2, contratosProduccion := true } = .robusto := by decide +kernel

example : veredictoEfecto "5.n3" { puestoOcupadoDias := 19 * mes, contratosProduccionPuesto := true } = .robusto := by decide +kernel

example : veredictoEfecto "5.n1" { diasContratados := 17 * mes, numeroContratos := 2, contratosProduccion := true } = .contradictorio := by decide +kernel

-- a6
example : veredictoConforme { contratoTemporal := true } = .contradictorio := by decide +kernel

example : veredictoConforme { contratoTemporal := true, mismosDerechos := true } = .robusto := by decide +kernel

example : veredictoConforme { derechoPorAntiguedad := true } = .contradictorio := by decide +kernel

example : veredictoEfecto "6.n2" { contratoTemporal := true, mismosDerechos := true, derechoProporcional := true } = .interpretativo := by decide +kernel

-- a7
example : veredictoConforme { contratoDeterminado := true, causaProduccion := true } = .contradictorio := by decide +kernel

example : veredictoConforme { contratoDeterminado := true, causaProduccion := true, obligacionLegalCopia := true } = .interpretativo := by decide +kernel

example : veredictoConforme { contratoDeterminado := true, causaProduccion := true, notificacion := true } = .interpretativo := by decide +kernel

example : veredictoConforme { contratoDeterminado := false } = .robusto := by decide +kernel

-- a8
example : veredictoConforme { convenioColectivo := true, medidasFormacion := true } = .interpretativo := by decide +kernel

example : veredictoConforme { convenioColectivo := true } = .contradictorio := by decide +kernel

example : veredictoConforme { convenioColectivo := false } = .robusto := by decide +kernel

-- a9
example : veredictoConforme { supuestosApartados45 := true } = .contradictorio := by decide +kernel

example : veredictoConforme { supuestosApartados45 := true, documentoFacilitado := true, informacionRLT := true } = .robusto := by decide +kernel

example : veredictoConforme { limitesSobrepasados := true } = .contradictorio := by decide +kernel

example : veredictoConforme { limitesSobrepasados := true, documentoEmitido := true, conocimientoPuesto := true } = .robusto := by decide +kernel

end ET.A15
