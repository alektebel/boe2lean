import LexBOE
/-!
# ET art. 33 — El Fondo de Garantía Salarial

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 12 meses (aproximación del formalizador).
* Dinero en céntimos. El SMI diario se fija como constante del formalizador.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las referencias a otros artículos o leyes (arts. 26.1, 50, 51, 52, 40.1, 41.3, 32, 1.2,
  la Ley Concursal, el RD 1620/2011, la Ley 36/2011…) no se formalizan; se mencionan en
  comentarios.
-/

namespace ET.A33
open LexBOE

def mes : Nat := 30
def ano : Nat := 12 * mes
/-- Salario mínimo interprofesional diario en céntimos (valor del formalizador). -/
def smiDiario : Nat := 2000

/-- Hechos de una situación relativa al Fondo de Garantía Salarial. -/
structure Caso where
  -- a1
  insolvenciaOConcurso : Bool := false
  abonaSalariosPendientes : Bool := false
  importeAbonadoSalarios : Nat := 0
  diasSalarioPendiente : Nat := 0
  -- a2
  indemnizacionReconocida : Bool := false
  causaLegalIndemnizacion : Bool := false
  abonaIndemnizacion : Bool := false
  importeIndemnizacion : Nat := 0
  salarioDiarioBase : Nat := 0
  supuesto413 : Bool := false
  supuesto112Hogar : Bool := false
  supuestoTemporal : Bool := false
  -- a3
  procedimientoConcursal : Bool := false
  conocimientoCreditos : Bool := false
  juezCitaFondo : Bool := false
  fondoPersonado : Bool := false
  solicitudPrestacion : Bool := false
  creditosEnLista : Bool := false
  cuantiaReconocida : Nat := 0
  cuantiaSolicitada : Nat := 0
  solicitudReducidaOReembolso : Bool := false
  cuantiaPercibida : Bool := false
  -- a4
  expedienteInstruido : Bool := false
  fondoAsumeObligaciones : Bool := false
  subrogacion : Bool := false
  creditosConcurrentes : Bool := false
  abonoProrrata : Bool := false
  -- a5
  aportacionesEmpresarios : Bool := false
  procedimientoFijacionTipo : Bool := false
  tipoCotizacionFijado : Bool := false
  -- a6
  ejecucionInstada : Bool := false
  satisfaccionCreditos : Bool := false
  resolucionInsolvencia : Bool := false
  audienciaFondo : Bool := false
  -- a7
  prescripcionAno : Bool := false
  interrupcion : Bool := false
  -- a9
  trabajoHabitualEspana : Bool := false
  empresaDosEstados : Bool := false
  procedimientoColectivoExtranjero : Bool := false
  autoridadDecididoApertura : Bool := false
  fondoSolicitaInformacion : Bool := false
  fondoPideColaboracion : Bool := false
  -- a10
  procedimientoConcursalEspana : Bool := false
  empresaOtroEstado : Bool := false
  fondoProporcionaInformacion : Bool := false
  fondoPrestaColaboracion : Bool := false
  -- a11
  expedienteComprobacion : Bool := false
  resolucionEnPlazo : Bool := false
  notificacionEnPlazo : Bool := false
  silencioEstimada : Bool := false
  personasNoBeneficiarias : Bool := false
  cuantiaSuperiorLimites : Bool := false
  demandaEnPlazo : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «en los casos que legalmente procedan» -/
  legalmenteProceda : Bool
  /-- a3 «lo que a su derecho convenga» -/
  aSuDerechoConvenga : Bool
  /-- a3 «la cantidad que corresponda» -/
  cantidadQueCorresponda : Bool
  /-- a10 «hayan ejercido o ejerzan habitualmente su trabajo» -/
  habitualmente : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

/-- Límite de abono de salarios: doble del SMI diario por días pendientes, máx. 120 días. -/
def limiteSalarios (s : Caso) : Nat :=
  2 * smiDiario * (if s.diasSalarioPendiente > 120 then 120 else s.diasSalarioPendiente)

/-- Límite de indemnización según el supuesto. -/
def limiteIndemnizacion (s : Caso) : Nat :=
  if s.supuesto413 then 9 * mes
  else if s.supuesto112Hogar then 6 * mes
  else ano

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .definicion,
    texto := "El Fondo de Garantía Salarial, organismo autónomo adscrito al Ministerio de Empleo y Seguridad Social, con personalidad jurídica y capacidad de obrar para el cumplimiento de sus fines",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "1.n2", modalidad := .obligacion, destinatario := "El Fondo de Garantía Salarial",
    texto := "abonará a los trabajadores el importe de los salarios pendientes de pago a causa de insolvencia o concurso del empresario",
    supuesto := fun s => s.insolvenciaOConcurso, conducta := fun s => s.abonaSalariosPendientes },
  -- ref: ET art. 26.1
  { id := "1.n3", modalidad := .definicion,
    texto := "se considerará salario la cantidad reconocida como tal en acto de conciliación o en resolución judicial por todos los conceptos a que se refiere el artículo 26.1, así como los salarios de tramitación en los supuestos en que legalmente procedan",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "1.n4", modalidad := .prohibicion, destinatario := "el Fondo",
    texto := "sin que pueda el Fondo abonar, por uno u otro concepto, conjunta o separadamente, un importe superior a la cantidad resultante de multiplicar el doble del salario mínimo interprofesional diario, incluyendo la parte proporcional de las pagas extraordinarias, por el número de días de salario pendiente de pago, con un máximo de ciento veinte días",
    supuesto := fun s => s.insolvenciaOConcurso,
    conducta := fun s => s.importeAbonadoSalarios > limiteSalarios s },
  -- a2
  -- ref: ET arts. 50, 51, 52, 40.1, 41.3; TRLC arts. 181, 182; RD 1620/2011 art. 11.2
  { id := "2.n1", modalidad := .obligacion, destinatario := "El Fondo de Garantía Salarial",
    texto := "abonará indemnizaciones reconocidas como consecuencia de sentencia, auto, acto de conciliación judicial o resolución administrativa a favor de los trabajadores a causa de despido o extinción de los contratos conforme a los artículos 50, 51, 52, 40.1 y 41.3",
    supuesto := fun s => s.indemnizacionReconocida && s.causaLegalIndemnizacion,
    conducta := fun s => s.abonaIndemnizacion },
  { id := "2.n2", modalidad := .prohibicion,
    texto := "con el límite máximo de una anualidad",
    supuesto := fun s => s.indemnizacionReconocida && !s.supuesto413 && !s.supuesto112Hogar,
    conducta := fun s => s.importeIndemnizacion > limiteIndemnizacion s },
  { id := "2.n3", modalidad := .prohibicion, excepcionDe := ["2.n2"],
    texto := "excepto en el supuesto del artículo 41.3 de esta norma, en que el límite máximo será de 9 mensualidades",
    supuesto := fun s => s.supuesto413,
    conducta := fun s => s.importeIndemnizacion > 9 * mes },
  { id := "2.n4", modalidad := .prohibicion, excepcionDe := ["2.n2"],
    texto := "en que el límite será de 6 mensualidades",
    supuesto := fun s => s.supuesto112Hogar,
    conducta := fun s => s.importeIndemnizacion > 6 * mes },
  { id := "2.n5", modalidad := .prohibicion,
    texto := "sin que el salario diario, base del cálculo, pueda exceder del doble del salario mínimo interprofesional, incluyendo la parte proporcional de las pagas extraordinarias",
    supuesto := fun s => s.indemnizacionReconocida,
    conducta := fun s => s.salarioDiarioBase > 2 * smiDiario },
  { id := "2.n6", modalidad := .obligacion, destinatario := "El Fondo de Garantía Salarial",
    texto := "así como las indemnizaciones por extinción de contratos temporales o de duración determinada en los casos que legalmente procedan",
    supuesto := fun s => s.indemnizacionReconocida && s.supuestoTemporal && L.legalmenteProceda,
    conducta := fun s => s.abonaIndemnizacion },
  -- a3
  { id := "3.n1", modalidad := .obligacion, destinatario := "el juez",
    texto := "el juez, de oficio o a instancia de parte, citará al Fondo de Garantía Salarial",
    supuesto := fun s => s.procedimientoConcursal && s.conocimientoCreditos,
    conducta := fun s => s.juezCitaFondo },
  { id := "3.n2", modalidad := .efecto,
    texto := "sin cuyo requisito no asumirá este las obligaciones señaladas en los apartados anteriores",
    supuesto := fun s => s.procedimientoConcursal && !s.juezCitaFondo,
    conducta := fun s => !s.fondoAsumeObligaciones },
  { id := "3.n3", modalidad := .obligacion, destinatario := "El Fondo",
    texto := "El Fondo se personará en el expediente como responsable legal subsidiario del pago de los citados créditos",
    supuesto := fun s => s.procedimientoConcursal,
    conducta := fun s => s.fondoPersonado },
  { id := "3.n4", modalidad := .permiso, destinatario := "El Fondo",
    texto := "pudiendo instar lo que a su derecho convenga",
    supuesto := fun s => s.procedimientoConcursal,
    conducta := fun s => L.aSuDerechoConvenga },
  { id := "3.n5", modalidad := .efecto,
    texto := "sin perjuicio de que, una vez realizado, continúe como acreedor en el expediente",
    supuesto := fun s => s.procedimientoConcursal,
    conducta := fun s => true },
  { id := "3.n6", modalidad := .obligacion,
    texto := "el reconocimiento del derecho a la prestación exigirá que los créditos de los trabajadores aparezcan incluidos en la lista de acreedores o, en su caso, reconocidos como deudas de la masa por el órgano del concurso competente para ello en cuantía igual o superior a la que se solicita del Fondo",
    supuesto := fun s => s.solicitudPrestacion,
    conducta := fun s => s.creditosEnLista && s.cuantiaReconocida >= s.cuantiaSolicitada },
  { id := "3.n7", modalidad := .obligacion,
    texto := "la obligación de aquellos de reducir su solicitud o de reembolsar al Fondo la cantidad que corresponda cuando la cuantía reconocida en la lista definitiva fuese inferior a la solicitada o a la ya percibida",
    supuesto := fun s => s.cuantiaReconocida < s.cuantiaSolicitada || s.cuantiaPercibida,
    conducta := fun s => s.solicitudReducidaOReembolso },
  -- a4
  { id := "4.n1", modalidad := .obligacion, destinatario := "El Fondo",
    texto := "El Fondo asumirá las obligaciones especificadas en los apartados anteriores, previa instrucción de expediente para la comprobación de su procedencia",
    supuesto := fun s => s.expedienteInstruido,
    conducta := fun s => s.fondoAsumeObligaciones },
  -- ref: ET art. 32
  { id := "4.n2", modalidad := .obligacion, destinatario := "el Fondo de Garantía Salarial",
    texto := "el Fondo de Garantía Salarial se subrogará obligatoriamente en los derechos y acciones de los trabajadores",
    supuesto := fun s => s.fondoAsumeObligaciones,
    conducta := fun s => s.subrogacion },
  { id := "4.n3", modalidad := .efecto,
    texto := "conservando el carácter de créditos privilegiados que les confiere el artículo 32 de esta ley",
    supuesto := fun s => s.subrogacion,
    conducta := fun s => true },
  { id := "4.n4", modalidad := .efecto,
    texto := "Si dichos créditos concurriesen con los que puedan conservar los trabajadores por la parte no satisfecha por el Fondo, unos y otros se abonarán a prorrata de sus respectivos importes",
    supuesto := fun s => s.creditosConcurrentes,
    conducta := fun s => s.abonoProrrata },
  -- a5
  -- ref: ET art. 1.2
  { id := "5.n1", modalidad := .efecto,
    texto := "El Fondo de Garantía Salarial se financiará con las aportaciones efectuadas por todos los empresarios a que se refiere el artículo 1.2 de esta ley, tanto si son públicos como privados",
    supuesto := fun s => s.aportacionesEmpresarios,
    conducta := fun s => true },
  { id := "5.n2", modalidad := .obligacion, destinatario := "el Gobierno",
    texto := "El tipo de cotización se fijará por el Gobierno sobre los salarios que sirvan de base para el cálculo de la cotización",
    supuesto := fun s => s.procedimientoFijacionTipo,
    conducta := fun s => s.tipoCotizacionFijado },
  -- a6
  -- ref: Ley 36/2011
  { id := "6.n1", modalidad := .definicion,
    texto := "se entiende que existe insolvencia del empresario cuando, instada la ejecución en la forma establecida por la Ley 36/2011, de 10 de octubre, Reguladora de la Jurisdicción Social, no se consiga satisfacción de los créditos laborales",
    supuesto := fun s => s.ejecucionInstada && !s.satisfaccionCreditos,
    conducta := fun s => true },
  { id := "6.n2", modalidad := .obligacion,
    texto := "La resolución en que conste la declaración de insolvencia será dictada previa audiencia del Fondo de Garantía Salarial",
    supuesto := fun s => s.resolucionInsolvencia,
    conducta := fun s => s.audienciaFondo },
  -- a7
  { id := "7.n1", modalidad := .efecto,
    texto := "El derecho a solicitar del Fondo de Garantía Salarial el pago de las prestaciones que resultan de los apartados anteriores prescribirá al año de la fecha del acto de conciliación, sentencia, auto o resolución de la autoridad laboral",
    supuesto := fun _ => true,
    conducta := fun s => s.prescripcionAno },
  { id := "7.n2", modalidad := .efecto,
    texto := "Tal plazo se interrumpirá por el ejercicio de las acciones ejecutivas o de reconocimiento del crédito en procedimiento concursal y por las demás formas legales de interrupción de la prescripción",
    supuesto := fun s => s.interrupcion,
    conducta := fun s => true },
  -- a8
  { id := "8.n1", modalidad := .definicion,
    texto := "El Fondo de Garantía Salarial tendrá la consideración de parte en la tramitación de los procedimientos arbitrales",
    supuesto := fun _ => true, conducta := fun _ => true },
  -- a9
  { id := "9.n1", modalidad := .obligacion, destinatario := "El Fondo de Garantía Salarial",
    texto := "El Fondo de Garantía Salarial dispensará la protección regulada en este artículo en relación con los créditos impagados de los trabajadores que ejerzan o hayan ejercido habitualmente su trabajo en España",
    supuesto := fun s => s.trabajoHabitualEspana && s.empresaDosEstados && s.procedimientoColectivoExtranjero && s.autoridadDecididoApertura,
    conducta := fun s => true },
  { id := "9.n2", modalidad := .obligacion, destinatario := "Fondo de Garantía Salarial",
    texto := "este solicitará información de la institución de garantía del Estado miembro en el que se tramite el procedimiento colectivo de insolvencia",
    supuesto := fun s => s.trabajoHabitualEspana && s.empresaDosEstados && s.procedimientoColectivoExtranjero && s.autoridadDecididoApertura,
    conducta := fun s => s.fondoSolicitaInformacion },
  { id := "9.n3", modalidad := .obligacion, destinatario := "Fondo de Garantía Salarial",
    texto := "pedirá su colaboración para garantizar que las cantidades abonadas a los trabajadores sean tenidas en cuenta en el procedimiento",
    supuesto := fun s => s.trabajoHabitualEspana && s.empresaDosEstados && s.procedimientoColectivoExtranjero && s.autoridadDecididoApertura,
    conducta := fun s => s.fondoPideColaboracion },
  -- a10
  { id := "10.n1", modalidad := .obligacion, destinatario := "el Fondo de Garantía Salarial",
    texto := "el Fondo de Garantía Salarial estará obligado a proporcionar información a la institución de garantía del Estado en cuyo territorio los trabajadores de la empresa en estado de insolvencia hayan ejercido o ejerzan habitualmente su trabajo",
    supuesto := fun s => s.procedimientoConcursalEspana && s.empresaOtroEstado,
    conducta := fun s => s.fondoProporcionaInformacion },
  { id := "10.n2", modalidad := .obligacion, destinatario := "el Fondo de Garantía Salarial",
    texto := "el Fondo de Garantía Salarial prestará a la institución de garantía competente la colaboración que le sea requerida",
    supuesto := fun s => s.procedimientoConcursalEspana && s.empresaOtroEstado,
    conducta := fun s => s.fondoPrestaColaboracion },
  -- a11
  { id := "11.n1", modalidad := .obligacion, destinatario := "El Fondo",
    texto := "El Fondo procederá a la instrucción de un expediente para la comprobación de la procedencia de los salarios e indemnizaciones reclamados",
    supuesto := fun s => s.solicitudPrestacion,
    conducta := fun s => s.expedienteComprobacion },
  { id := "11.n2", modalidad := .obligacion, destinatario := "el órgano competente",
    texto := "el órgano competente dictará resolución en el plazo máximo de tres meses contados desde la presentación en forma de la solicitud",
    supuesto := fun s => s.expedienteComprobacion,
    conducta := fun s => s.resolucionEnPlazo },
  { id := "11.n3", modalidad := .obligacion,
    texto := "La notificación al interesado deberá ser cursada dentro del plazo de 10 días a partir de la fecha en que el acto haya sido dictado",
    supuesto := fun s => s.resolucionEnPlazo,
    conducta := fun s => s.notificacionEnPlazo },
  { id := "11.n4", modalidad := .permiso, destinatario := "el solicitante",
    texto := "el solicitante podrá entender estimada por silencio administrativo la solicitud de reconocimiento de las obligaciones con cargo al Fondo",
    supuesto := fun s => !s.resolucionEnPlazo,
    conducta := fun s => s.silencioEstimada },
  { id := "11.n5", modalidad := .prohibicion,
    texto := "sin que en ningún caso pueda obtenerse por silencio el reconocimiento de obligaciones en favor de personas que no puedan ser legalmente beneficiarias o por cuantía superior a la que resulte por aplicación de los límites previstos en los apartados anteriores",
    supuesto := fun s => !s.resolucionEnPlazo,
    conducta := fun s => s.personasNoBeneficiarias || s.cuantiaSuperiorLimites },
  { id := "11.n6", modalidad := .permiso,
    texto := "La resolución expresa posterior al vencimiento del plazo solo podrá dictarse de ser confirmatoria del reconocimiento de la obligación",
    supuesto := fun s => !s.resolucionEnPlazo,
    conducta := fun s => true },
  { id := "11.n7", modalidad := .permiso,
    texto := "se podrá solicitar un certificado acreditativo del silencio producido",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "11.n8", modalidad := .obligacion,
    texto := "en el que se incluirán las obligaciones con cargo al Fondo que, dentro de los límites previstos en los apartados anteriores, deben entenderse reconocidas",
    supuesto := fun s => s.silencioEstimada,
    conducta := fun s => true },
  { id := "11.n9", modalidad := .permiso,
    texto := "podrá interponerse demanda ante el órgano jurisdiccional del orden social competente en el plazo de dos meses contados desde el día siguiente al de la notificación",
    supuesto := fun s => s.notificacionEnPlazo,
    conducta := fun s => s.demandaEnPlazo }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- a1
example : veredictoConforme { insolvenciaOConcurso := true, abonaSalariosPendientes := false } = .contradictorio := by decide +kernel
example : veredictoConforme { insolvenciaOConcurso := true, abonaSalariosPendientes := true } = .robusto := by decide +kernel
example : veredictoConforme { insolvenciaOConcurso := false } = .robusto := by decide +kernel
example : veredictoConforme { insolvenciaOConcurso := true, abonaSalariosPendientes := true, importeAbonadoSalarios := 100000, diasSalarioPendiente := 10 } = .contradictorio := by decide +kernel

-- a2
example : veredictoConforme { indemnizacionReconocida := true, causaLegalIndemnizacion := true, abonaIndemnizacion := false } = .contradictorio := by decide +kernel
example : veredictoConforme { indemnizacionReconocida := true, causaLegalIndemnizacion := true, abonaIndemnizacion := true, importeIndemnizacion := 40000 } = .contradictorio := by decide +kernel
example : veredictoConforme { indemnizacionReconocida := true, causaLegalIndemnizacion := true, abonaIndemnizacion := true, supuesto413 := true, importeIndemnizacion := 250 } = .robusto := by decide +kernel
example : veredictoConforme { indemnizacionReconocida := true, supuestoTemporal := true, abonaIndemnizacion := false } = .interpretativo := by decide +kernel

-- a3
example : veredictoConforme { procedimientoConcursal := true, conocimientoCreditos := true, juezCitaFondo := false } = .contradictorio := by decide +kernel
example : veredictoConforme { procedimientoConcursal := true, conocimientoCreditos := true, juezCitaFondo := true, fondoPersonado := true } = .robusto := by decide +kernel
example : veredictoEfecto "3.n2" { procedimientoConcursal := true, juezCitaFondo := false, fondoAsumeObligaciones := false } = .robusto := by decide +kernel

-- a4
example : veredictoConforme { expedienteInstruido := true, fondoAsumeObligaciones := false } = .contradictorio := by decide +kernel
example : veredictoConforme { fondoAsumeObligaciones := true, subrogacion := false } = .contradictorio := by decide +kernel
example : veredictoEfecto "4.n4" { creditosConcurrentes := true, abonoProrrata := true } = .robusto := by decide +kernel

-- a5
example : veredictoConforme { procedimientoFijacionTipo := true, tipoCotizacionFijado := false } = .contradictorio := by decide +kernel
example : veredictoConforme { procedimientoFijacionTipo := true, tipoCotizacionFijado := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n1" { aportacionesEmpresarios := true } = .robusto := by decide +kernel

-- a6
example : veredictoConforme { resolucionInsolvencia := true, audienciaFondo := false } = .contradictorio := by decide +kernel
example : veredictoConforme { resolucionInsolvencia := true, audienciaFondo := true } = .robusto := by decide +kernel
example : veredictoConforme { ejecucionInstada := true, satisfaccionCreditos := false } = .robusto := by decide +kernel

-- a7
example : veredictoEfecto "7.n1" { prescripcionAno := true } = .robusto := by decide +kernel
example : veredictoEfecto "7.n2" { interrupcion := true } = .robusto := by decide +kernel
example : veredictoConforme { prescripcionAno := false } = .robusto := by decide +kernel

-- a8
example : veredictoConforme { } = .robusto := by decide +kernel
example : veredictoConforme { insolvenciaOConcurso := true, abonaSalariosPendientes := true } = .robusto := by decide +kernel
example : veredictoConforme { procedimientoConcursal := true, conocimientoCreditos := true, juezCitaFondo := true, fondoPersonado := true } = .robusto := by decide +kernel

-- a9
example : veredictoConforme { trabajoHabitualEspana := true, empresaDosEstados := true, procedimientoColectivoExtranjero := true, autoridadDecididoApertura := true, fondoSolicitaInformacion := false } = .contradictorio := by decide +kernel
example : veredictoConforme { trabajoHabitualEspana := true, empresaDosEstados := true, procedimientoColectivoExtranjero := true, autoridadDecididoApertura := true, fondoSolicitaInformacion := true, fondoPideColaboracion := true } = .robusto := by decide +kernel
example : veredictoConforme { trabajoHabitualEspana := false } = .robusto := by decide +kernel

-- a10
example : veredictoConforme { procedimientoConcursalEspana := true, empresaOtroEstado := true, fondoProporcionaInformacion := false } = .contradictorio := by decide +kernel
example : veredictoConforme { procedimientoConcursalEspana := true, empresaOtroEstado := true, fondoProporcionaInformacion := true, fondoPrestaColaboracion := true } = .robusto := by decide +kernel
example : veredictoConforme { procedimientoConcursalEspana := false } = .robusto := by decide +kernel

-- a11
example : veredictoConforme { expedienteComprobacion := true, resolucionEnPlazo := false } = .contradictorio := by decide +kernel
example : veredictoConforme { expedienteComprobacion := true, resolucionEnPlazo := true, notificacionEnPlazo := false } = .contradictorio := by decide +kernel
example : veredictoConforme { resolucionEnPlazo := false, silencioEstimada := true, personasNoBeneficiarias := true } = .contradictorio := by decide +kernel
example : veredictoConforme { resolucionEnPlazo := false, silencioEstimada := true, personasNoBeneficiarias := false, cuantiaSuperiorLimites := false } = .robusto := by decide +kernel

end ET.A33
