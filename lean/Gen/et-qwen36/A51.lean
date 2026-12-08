import LexBOE
/-!
# ET art. 51 — Despido colectivo

Modelado (aproximación del formalizador):
* Duraciones en días; «mes» = 30 días. Dinero en céntimos (no se usa cuantía concreta).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Sólo se formalizan las reglas decidablemente comprobables y relevantes; las restantes
  (contenido mínimo de la consulta, extremos a)-g) de la comunicación, contenido del
  informe de Inspección, tramitación de la fuerza mayor, verificación del plan de
  recolocación…) son declarativas/procedimentales y se omiten para mantener el modelo
  decidable y focalizado. Ver `-- NO FORMALIZADO:` abajo.
-/

namespace ET.A51
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de despido colectivo. -/
structure Caso where
  -- a1
  afectados : Nat := 0
  plantilla : Nat := 0
  periodoDias : Nat := 0
  causaEconomica : Bool := false
  causaTecnica : Bool := false
  causaOrganizativa : Bool := false
  causaProduccion : Bool := false
  disminucionPersistente : Bool := false
  cesacionTotal : Bool := false
  extinciones52c : Bool := false
  periodosSucesivos : Bool := false
  -- a2
  procesoConsultas : Bool := false
  duracionConsultas : Nat := 0
  miembrosComision : Nat := 0
  variosCentros : Bool := false
  comisionConstituida : Bool := false
  comunicoApertura : Bool := false
  consultasTerminadas : Bool := false
  resultadoComunicado : Bool := false
  decisionComunicada : Bool := false
  diasUltimaReunion : Nat := 0
  acuerdoAlcanzado : Bool := false
  -- a3
  daCuentaVenta : Bool := false
  -- a4
  acuerdoOCision : Bool := false
  notificaDespidos : Bool := false
  diasAperturaAEfectos : Nat := 0
  -- a5
  esDespidoColectivo : Bool := false
  prioridadRepresentantes : Bool := false
  -- a6
  demandaRepresentantes : Bool := false
  impugnaDecision : Bool := false
  impugnaAcuerdo : Bool := false
  -- a7
  fuerzaMayor : Bool := false
  constatadaFM : Bool := false
  decisionExtincion : Bool := false
  trasladoDecision : Bool := false
  -- a8
  decisionPorControl : Bool := false
  justificacionInfo : Bool := false
  -- a9
  trabajadores55NoMutualistas : Bool := false
  abonaCuotas : Bool := false
  empresaConcursal : Bool := false
  -- a10
  planRecolocacion : Bool := false
  costeTrabajadores : Bool := false
  -- a11
  trabajadores50 : Bool := false
  aportacionEconomica : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «sin que concurran causas nuevas que justifiquen tal actuación» -/
  causasJustifican : Bool
  /-- a2 «las partes deberán negociar de buena fe» -/
  buenaFe : Bool
  /-- a3 «excepto de aquellos que constituyen el tráfico normal de la misma» -/
  traficoNormal : Bool
  /-- a6 «abuso de derecho» -/
  abusoDerecho : Bool
  /-- a8 «la información necesaria» -/
  informacionNecesaria : Bool
  /-- a10 «medidas sociales de acompañamiento asumidas por el empresario» -/
  medidasAsumidas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

/-- Umbral de extinciones según tamaño de empresa (a1). -/
def umbral (s : Caso) : Nat :=
  if s.plantilla < 100 then 10
  else if s.plantilla ≤ 300 then s.plantilla * 10 / 100
  else 30

def afectaMas50PorCiento (s : Caso) : Bool :=
  s.afectados * 100 > s.plantilla * 50

def limiteConsultas (s : Caso) : Nat :=
  if s.plantilla < 50 then 15 else 30

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .definicion,
    texto := "se entenderá por despido colectivo la extinción de contratos de trabajo fundada en causas económicas, técnicas, organizativas o de producción cuando, en un periodo de noventa días, la extinción afecte al menos a",
    supuesto := fun s => (s.causaEconomica || s.causaTecnica || s.causaOrganizativa || s.causaProduccion) && s.periodoDias ≤ 90 && s.afectados ≥ umbral s,
    conducta := fun _ => true },
  { id := "1.n3", modalidad := .definicion,
    texto := "se entenderá que la disminución es persistente si durante tres trimestres consecutivos el nivel de ingresos ordinarios o ventas de cada trimestre es inferior al registrado en el mismo trimestre del año anterior",
    supuesto := fun s => s.causaEconomica, conducta := fun s => s.disminucionPersistente },
  { id := "1.n7", modalidad := .definicion,
    texto := "Se entenderá igualmente como despido colectivo la extinción de los contratos de trabajo que afecten a la totalidad de la plantilla de la empresa",
    supuesto := fun s => s.cesacionTotal && s.afectados > 5 && s.afectados ≥ s.plantilla,
    conducta := fun _ => true },
  -- ref: ET art. 52.c)
  { id := "1.n9", modalidad := .definicion,
    texto := "dichas nuevas extinciones se considerarán efectuadas en fraude de ley",
    supuesto := fun s => s.extinciones52c && s.periodosSucesivos && s.afectados < umbral s && !L.causasJustifican,
    conducta := fun _ => true },
  { id := "1.n10", modalidad := .nulidad,
    texto := "serán declaradas nulas y sin efecto",
    supuesto := fun s => s.extinciones52c && s.periodosSucesivos && s.afectados < umbral s && !L.causasJustifican,
    conducta := fun _ => true },
  -- a2
  { id := "2.n1", modalidad := .obligacion, destinatario := "empresario",
    texto := "El despido colectivo deberá ir precedido de un periodo de consultas con los representantes legales de los trabajadores de una duración no superior a treinta días naturales, o de quince en el caso de empresas de menos de cincuenta trabajadores",
    supuesto := fun s => s.procesoConsultas, conducta := fun s => s.duracionConsultas ≤ limiteConsultas s },
  { id := "2.n5", modalidad := .obligacion,
    texto := "La comisión negociadora estará integrada por un máximo de trece miembros en representación de cada una de las partes",
    supuesto := fun s => s.procesoConsultas, conducta := fun s => s.miembrosComision ≤ 13 },
  { id := "2.n7", modalidad := .obligacion,
    texto := "La comisión representativa de los trabajadores deberá quedar constituida con carácter previo a la comunicación empresarial de apertura del periodo de consultas",
    supuesto := fun s => s.procesoConsultas, conducta := fun s => !s.comunicoApertura || s.comisionConstituida },
  { id := "2.n14", modalidad := .obligacion, destinatario := "empresario",
    texto := "La comunicación de la apertura del periodo de consultas se realizará mediante escrito dirigido por el empresario a los representantes legales de los trabajadores",
    supuesto := fun s => s.procesoConsultas, conducta := fun s => s.comunicoApertura },
  { id := "2.n31", modalidad := .obligacion, destinatario := "las partes",
    texto := "Durante el periodo de consultas, las partes deberán negociar de buena fe, con vistas a la consecución de un acuerdo",
    supuesto := fun s => s.procesoConsultas, conducta := fun _ => L.buenaFe },
  { id := "2.n40", modalidad := .obligacion, destinatario := "el empresario",
    texto := "Transcurrido el periodo de consultas el empresario comunicará a la autoridad laboral el resultado del mismo",
    supuesto := fun s => s.procesoConsultas && s.consultasTerminadas, conducta := fun s => s.resultadoComunicado },
  { id := "2.n43", modalidad := .efecto,
    texto := "se producirá la caducidad del procedimiento de despido colectivo",
    supuesto := fun s => s.procesoConsultas && !s.decisionComunicada && s.diasUltimaReunion > 15,
    conducta := fun _ => true },
  -- NO FORMALIZADO: el contenido mínimo de la consulta (2.2), la circunscripción por
  -- centros (2.3), los extremos a)-g) de la comunicación (2.5), la memoria explicativa,
  -- el traslado/Informe de Inspección (2.6-2.8) y las facultades de la autoridad laboral
  -- (2.9) son declarativas o de procedimiento; se omiten por no ser decidablemente
  -- relevantes para los casos de prueba.
  -- a3
  { id := "3.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "se dará cuenta por el empresario de la venta de los bienes de la empresa, excepto de aquellos que constituyen el tráfico normal de la misma, a los representantes legales de los trabajadores y, asimismo, a la autoridad competente",
    supuesto := fun s => afectaMas50PorCiento s, conducta := fun s => s.daCuentaVenta },
  -- a4
  -- ref: ET art. 53.1
  { id := "4.n1", modalidad := .permiso, destinatario := "el empresario",
    texto := "el empresario podrá notificar los despidos individualmente a los trabajadores afectados",
    supuesto := fun s => s.acuerdoOCision, conducta := fun s => s.notificaDespidos },
  { id := "4.n3", modalidad := .obligacion, destinatario := "el empresario",
    texto := "deberán haber transcurrido como mínimo treinta días entre la fecha de la comunicación de la apertura del periodo de consultas a la autoridad laboral y la fecha de efectos del despido",
    supuesto := fun s => s.acuerdoOCision, conducta := fun s => s.diasAperturaAEfectos ≥ 30 },
  -- a5
  { id := "5.n1", modalidad := .derecho, destinatario := "Los representantes legales de los trabajadores",
    texto := "Los representantes legales de los trabajadores tendrán prioridad de permanencia en la empresa",
    supuesto := fun s => s.esDespidoColectivo, conducta := fun s => s.prioridadRepresentantes },
  -- a6
  { id := "6.n1", modalidad := .permiso,
    texto := "La decisión empresarial podrá impugnarse a través de las acciones previstas para este despido",
    supuesto := fun s => s.decisionComunicada, conducta := fun s => s.impugnaDecision },
  { id := "6.n2", modalidad := .efecto,
    texto := "La interposición de la demanda por los representantes de los trabajadores paralizará la tramitación de las acciones individuales iniciadas",
    supuesto := fun s => s.demandaRepresentantes, conducta := fun _ => true },
  { id := "6.n3", modalidad := .permiso, destinatario := "La autoridad laboral",
    texto := "La autoridad laboral podrá impugnar los acuerdos adoptados en el periodo de consultas",
    supuesto := fun s => s.acuerdoAlcanzado && (L.abusoDerecho || s.impugnaAcuerdo), conducta := fun s => s.impugnaAcuerdo },
  -- a7
  -- NO FORMALIZADO: el procedimiento de fuerza mayor (solicitud, prueba, plazo de cinco
  -- días, Fondo de Garantía) es procedimental; sólo se recogen la constatación y el traslado.
  { id := "7.n1", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "La existencia de fuerza mayor, como causa motivadora de la extinción de los contratos de trabajo, deberá ser constatada por la autoridad laboral",
    supuesto := fun s => s.fuerzaMayor, conducta := fun s => s.constatadaFM },
  { id := "7.n8", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa deberá dar traslado de dicha decisión a los representantes de los trabajadores y a la autoridad laboral",
    supuesto := fun s => s.fuerzaMayor && s.decisionExtincion, conducta := fun s => s.trasladoDecision },
  -- a8
  { id := "8.n1", modalidad := .efecto,
    texto := "Las obligaciones de información y documentación previstas en este artículo se aplicarán con independencia de que la decisión relativa a los despidos colectivos haya sido tomada por el empresario o por la empresa que ejerza el control sobre él",
    supuesto := fun s => s.decisionPorControl, conducta := fun _ => true },
  { id := "8.n2", modalidad := .prohibicion, destinatario := "el empresario",
    texto := "Cualquier justificación del empresario basada en el hecho de que la empresa que tomó la decisión no le ha facilitado la información necesaria no podrá ser tomada en consideración a tal efecto",
    supuesto := fun _ => true, conducta := fun s => s.justificacionInfo },
  -- a9
  -- ref: LGSS (texto refundido)
  { id := "9.n1", modalidad := .obligacion,
    texto := "existirá la obligación de abonar las cuotas destinadas a la financiación de un convenio especial respecto de los trabajadores anteriormente señalados",
    supuesto := fun s => s.trabajadores55NoMutualistas && !s.empresaConcursal, conducta := fun s => s.abonaCuotas },
  -- a10
  { id := "10.n1", modalidad := .obligacion, destinatario := "La empresa",
    texto := "deberá ofrecer a los trabajadores afectados un plan de recolocación externa a través de empresas de recolocación autorizadas",
    supuesto := fun s => s.afectados > 50 && !s.empresaConcursal, conducta := fun s => s.planRecolocacion },
  { id := "10.n4", modalidad := .prohibicion, destinatario := "los trabajadores",
    texto := "El coste de la elaboración e implantación de dicho plan no recaerá en ningún caso sobre los trabajadores",
    supuesto := fun s => s.planRecolocacion, conducta := fun s => s.costeTrabajadores },
  -- NO FORMALIZADO: el contenido del plan (formación, orientación, atención personalizada,
  -- búsqueda activa), su duración mínima de seis meses, la verificación por el servicio
  -- público de empleo y la reclamación de cumplimiento son procedimentales.
  -- a11
  { id := "11.n1", modalidad := .obligacion, destinatario := "Las empresas",
    texto := "deberán efectuar una aportación económica al Tesoro Público de acuerdo con lo establecido legalmente",
    supuesto := fun s => s.trabajadores50, conducta := fun s => s.aportacionEconomica }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- a1
example : veredictoEfecto "1.n10"
    { extinciones52c := true, periodosSucesivos := true, afectados := 5, plantilla := 50 }
    = .interpretativo := by decide +kernel

example : veredictoEfecto "1.n10"
    { extinciones52c := false, periodosSucesivos := true, afectados := 5, plantilla := 50 }
    = .contradictorio := by decide +kernel

example : veredictoConforme
    { afectados := 10, plantilla := 50, periodoDias := 90, causaEconomica := true }
    = .robusto := by decide +kernel

-- a2
example : veredictoConforme
    { procesoConsultas := true, miembrosComision := 15, comunicoApertura := true,
      comisionConstituida := true, duracionConsultas := 0 }
    = .contradictorio := by decide +kernel

example : veredictoConforme { procesoConsultas := false } = .robusto := by decide +kernel

example : veredictoConforme
    { procesoConsultas := true, miembrosComision := 10, comunicoApertura := true,
      comisionConstituida := true, duracionConsultas := 0 }
    = .interpretativo := by decide +kernel

-- a3
example : veredictoConforme { plantilla := 90, afectados := 46, daCuentaVenta := false }
    = .contradictorio := by decide +kernel

example : veredictoConforme { plantilla := 90, afectados := 46, daCuentaVenta := true }
    = .robusto := by decide +kernel

example : veredictoConforme { plantilla := 90, afectados := 40, daCuentaVenta := false }
    = .robusto := by decide +kernel

-- a4
example : veredictoConforme { acuerdoOCision := true, diasAperturaAEfectos := 20 }
    = .contradictorio := by decide +kernel

example : veredictoConforme { acuerdoOCision := true, diasAperturaAEfectos := 30 }
    = .robusto := by decide +kernel

example : veredictoConforme { acuerdoOCision := false, diasAperturaAEfectos := 0 }
    = .robusto := by decide +kernel

-- a5
example : veredictoConforme { esDespidoColectivo := true, prioridadRepresentantes := false }
    = .contradictorio := by decide +kernel

example : veredictoConforme { esDespidoColectivo := true, prioridadRepresentantes := true }
    = .robusto := by decide +kernel

example : veredictoConforme { esDespidoColectivo := false } = .robusto := by decide +kernel

-- a6
example : veredictoEfecto "6.n2" { demandaRepresentantes := true } = .robusto := by decide +kernel

example : veredictoEfecto "6.n2" { demandaRepresentantes := false } = .contradictorio := by decide +kernel

example : veredictoConforme { demandaRepresentantes := true } = .robusto := by decide +kernel

-- a7
example : veredictoConforme { fuerzaMayor := true, constatadaFM := false }
    = .contradictorio := by decide +kernel

example : veredictoConforme { fuerzaMayor := true, constatadaFM := true }
    = .robusto := by decide +kernel

example : veredictoConforme { fuerzaMayor := false } = .robusto := by decide +kernel

-- a8
example : veredictoConforme { justificacionInfo := true } = .contradictorio := by decide +kernel

example : veredictoConforme { justificacionInfo := false } = .robusto := by decide +kernel

example : veredictoEfecto "8.n1" { decisionPorControl := true } = .robusto := by decide +kernel

-- a9
example : veredictoConforme { trabajadores55NoMutualistas := true, abonaCuotas := false }
    = .contradictorio := by decide +kernel

example : veredictoConforme { trabajadores55NoMutualistas := true, abonaCuotas := true }
    = .robusto := by decide +kernel

example : veredictoConforme
    { trabajadores55NoMutualistas := true, empresaConcursal := true, abonaCuotas := false }
    = .robusto := by decide +kernel

-- a10
example : veredictoConforme { afectados := 60, plantilla := 200, planRecolocacion := false }
    = .contradictorio := by decide +kernel

example : veredictoConforme
    { afectados := 60, plantilla := 200, planRecolocacion := true, costeTrabajadores := false }
    = .robusto := by decide +kernel

example : veredictoConforme
    { afectados := 60, plantilla := 200, empresaConcursal := true, planRecolocacion := false }
    = .robusto := by decide +kernel

-- a11
example : veredictoConforme { trabajadores50 := true, aportacionEconomica := false }
    = .contradictorio := by decide +kernel

example : veredictoConforme { trabajadores50 := true, aportacionEconomica := true }
    = .robusto := by decide +kernel

example : veredictoConforme { trabajadores50 := false } = .robusto := by decide +kernel

end ET.A51

