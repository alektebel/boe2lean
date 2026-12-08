import LexBOE
/-!
# ET art. 34 — Jornada

Modelado:
* Duraciones en días (`mes := 30`); los plazos en meses/años se codifican como `Nat`
  (meses, años) según la unidad natural de cada frase.
* Cada término abierto («más representativas», «razonables y proporcionadas»,
  «oposición motivada», «razones objetivas», «cambio de circunstancias que así lo
  justifique», «razones objetivas motivadas», «peculiaridades que lo requieran») es un
  `Bool` de `Lectura`; los veredictos cuantifican sobre él y nunca se resuelve dentro
  de una regla.
-/

namespace ET.A34
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de jornada. -/
structure Caso where
  -- a1
  jornadaPactada : Bool := false
  horasSemanalesPromedio : Nat := 40        -- promedio anual de trabajo efectivo
  -- a2
  pactoDistribucionIrregular : Bool := false -- convenio o acuerdo
  distribucionIrregular : Bool := false
  descansoMinimosRespetados : Bool := true
  preavisoDias : Nat := 5
  compensacionPactada : Bool := true         -- convenio/acuerdo sobre compensación
  diferenciasCompensadas : Bool := true
  mesesParaCompensar : Nat := 0
  -- a3
  descansoEntreJornadasHoras : Nat := 12
  horasOrdinariasDiarias : Nat := 0
  otraDistribucionDiaria : Bool := false     -- convenio/acuerdo
  descansoEntreJornadasRespetado : Bool := true
  menorDeDieciocho : Bool := false
  horasDiariasMenor : Nat := 0
  -- a4
  jornadaDiariaContinuadaMinutos : Nat := 0
  descansoJornadaMinutos : Nat := 0
  descansoEfectivo : Bool := false
  -- a5
  enPuestoComienzo : Bool := true
  enPuestoFinal : Bool := true
  -- a6
  calendarioElaborado : Bool := true
  calendarioExpuesto : Bool := true
  -- a7
  gobiernoEstablece : Bool := false
  gobiernoEstableceAmpliacion : Bool := false
  -- a8
  solicitudAdaptacion : Bool := false
  empresaResponde : Bool := true
  adaptacionConcedida : Bool := false
  hijosMenoresDoce : Bool := false
  convenioRegulaEjercicio : Bool := false
  plazoNegociacionVencido : Bool := false
  procesoNegociacionAbierto : Bool := false
  negociacionDias : Nat := 0
  procesoFinalizado : Bool := false
  aceptacionComunicada : Bool := false
  propuestaAlternativa : Bool := false
  negativaMotivada : Bool := false
  regresoSolicitado : Bool := false
  periodoConcluido : Bool := false
  causasDecaidas : Bool := false
  regresoConcedido : Bool := true
  deniegaRegreso : Bool := false
  cambioCircunstancias : Bool := false
  -- a9
  registroDiario : Bool := true
  registroIncluyeHorario : Bool := true
  registroOrganizado : Bool := true
  conservacionAnios : Nat := 4
  registrosADisposicion : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición, con la frase literal. -/
structure Lectura where
  /-- a7 «previa consulta a las organizaciones sindicales y empresariales más representativas»:
  ¿qué organizaciones son «más representativas»? -/
  representativas : Bool
  /-- a7 «para aquellos sectores, trabajos y categorías profesionales que por sus
  peculiaridades así lo requieran». -/
  peculiaridadesRequieren : Bool
  /-- a8 «Dichas adaptaciones deberán ser razonables y proporcionadas…». -/
  razonablesProporcionadas : Bool
  /-- a8 «presumiéndose su concesión si no concurre oposición motivada expresa…». -/
  oposicionMotivada : Bool
  /-- a8 «se motivarán las razones objetivas en las que se sustenta la decisión». -/
  razonesObjetivas : Bool
  /-- a8 «de concurrir un cambio de circunstancias que así lo justifique». -/
  cambioJustifica : Bool
  /-- a8 «la empresa sólo podrá denegar el regreso solicitado cuando existan razones
  objetivas motivadas para ello». -/
  razonesObjetivasMotivadas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].flatMap fun f =>
        [true, false].map fun g => ⟨a, b, c, d, e, f, g⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .definicion,
    texto := "La duración de la jornada de trabajo será la pactada en los convenios colectivos o contratos de trabajo.",
    supuesto := fun _ => true, conducta := fun s => s.jornadaPactada },
  { id := "1.n2", modalidad := .prohibicion,
    texto := "La duración máxima de la jornada ordinaria de trabajo será de cuarenta horas semanales de trabajo efectivo de promedio en cómputo anual.",
    supuesto := fun _ => true, conducta := fun s => s.horasSemanalesPromedio > 40 },
  -- a2
  { id := "2.n1", modalidad := .permiso, destinatario := "convenio colectivo o acuerdo",
    texto := "se podrá establecer la distribución irregular de la jornada a lo largo del año",
    supuesto := fun s => s.pactoDistribucionIrregular, conducta := fun s => s.distribucionIrregular },
  { id := "2.n2", modalidad := .permiso, destinatario := "la empresa",
    texto := "En defecto de pacto, la empresa podrá distribuir de manera irregular a lo largo del año el diez por ciento de la jornada de trabajo.",
    supuesto := fun s => !s.pactoDistribucionIrregular, conducta := fun s => s.distribucionIrregular },
  { id := "2.n3", modalidad := .obligacion,
    texto := "Dicha distribución deberá respetar en todo caso los periodos mínimos de descanso diario y semanal previstos en la ley",
    supuesto := fun s => s.distribucionIrregular, conducta := fun s => s.descansoMinimosRespetados },
  -- ref: ET art. 34.2 (descanso mínimo «previsto en la ley»)
  { id := "2.n4", modalidad := .obligacion, destinatario := "el trabajador",
    texto := "el trabajador deberá conocer con un preaviso mínimo de cinco días el día y la hora de la prestación de trabajo resultante de aquella",
    supuesto := fun s => s.distribucionIrregular, conducta := fun s => s.preavisoDias ≥ 5 },
  -- NO FORMALIZADO: «La compensación … será exigible según lo acordado en convenio
  -- colectivo o, a falta de previsión al respecto, por acuerdo…»: la remisión al
  -- convenio/acuerdo se captura sólo en su defecto (2.n5).
  { id := "2.n5", modalidad := .obligacion,
    texto := "En defecto de pacto, las diferencias derivadas de la distribución irregular de la jornada deberán quedar compensadas en el plazo de doce meses desde que se produzcan.",
    supuesto := fun s => s.distribucionIrregular && !s.compensacionPactada,
    conducta := fun s => s.diferenciasCompensadas || s.mesesParaCompensar ≤ 12 },
  -- a3
  { id := "3.n1", modalidad := .obligacion,
    texto := "Entre el final de una jornada y el comienzo de la siguiente mediarán, como mínimo, doce horas.",
    supuesto := fun _ => true, conducta := fun s => s.descansoEntreJornadasHoras ≥ 12 },
  { id := "3.n2", modalidad := .prohibicion,
    texto := "El número de horas ordinarias de trabajo efectivo no podrá ser superior a nueve diarias",
    supuesto := fun s => !s.otraDistribucionDiaria, conducta := fun s => s.horasOrdinariasDiarias > 9 },
  { id := "3.n3", modalidad := .permiso, excepcionDe := ["3.n2"],
    texto := "salvo que por convenio colectivo o, en su defecto, acuerdo entre la empresa y los representantes de los trabajadores, se establezca otra distribución del tiempo de trabajo diario, respetando en todo caso el descanso entre jornadas",
    supuesto := fun s => s.otraDistribucionDiaria && s.descansoEntreJornadasRespetado,
    conducta := fun _ => true },
  { id := "3.n4", modalidad := .prohibicion,
    texto := "Los trabajadores menores de dieciocho años no podrán realizar más de ocho horas diarias de trabajo efectivo",
    supuesto := fun s => s.menorDeDieciocho, conducta := fun s => s.horasDiariasMenor > 8 },
  -- a4
  { id := "4.n1", modalidad := .obligacion,
    texto := "Siempre que la duración de la jornada diaria continuada exceda de seis horas, deberá establecerse un periodo de descanso durante la misma de duración no inferior a quince minutos.",
    supuesto := fun s => s.jornadaDiariaContinuadaMinutos > 360,
    conducta := fun s => s.descansoJornadaMinutos ≥ 15 },
  { id := "4.n2", modalidad := .definicion,
    texto := "Este periodo de descanso se considerará tiempo de trabajo efectivo cuando así esté establecido o se establezca por convenio colectivo o contrato de trabajo.",
    supuesto := fun s => s.descansoEfectivo, conducta := fun _ => true },
  { id := "4.n3", modalidad := .obligacion,
    texto := "En el caso de los trabajadores menores de dieciocho años, el periodo de descanso tendrá una duración mínima de treinta minutos, y deberá establecerse siempre que la duración de la jornada diaria continuada exceda de cuatro horas y media.",
    supuesto := fun s => s.menorDeDieciocho && s.jornadaDiariaContinuadaMinutos > 270,
    conducta := fun s => s.descansoJornadaMinutos ≥ 30 },
  -- a5
  { id := "5.n1", modalidad := .obligacion, destinatario := "el trabajador",
    texto := "El tiempo de trabajo se computará de modo que tanto al comienzo como al final de la jornada diaria el trabajador se encuentre en su puesto de trabajo.",
    supuesto := fun _ => true, conducta := fun s => s.enPuestoComienzo && s.enPuestoFinal },
  -- a6
  { id := "6.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "Anualmente se elaborará por la empresa el calendario laboral",
    supuesto := fun _ => true, conducta := fun s => s.calendarioElaborado },
  { id := "6.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "debiendo exponerse un ejemplar del mismo en un lugar visible de cada centro de trabajo",
    supuesto := fun s => s.calendarioElaborado, conducta := fun s => s.calendarioExpuesto },
  -- a7
  { id := "7.n1", modalidad := .permiso, destinatario := "El Gobierno",
    texto := "podrá establecer ampliaciones o limitaciones en la ordenación y duración de la jornada de trabajo y de los descansos",
    supuesto := fun s => s.gobiernoEstablece && L.representativas && L.peculiaridadesRequieren,
    conducta := fun s => s.gobiernoEstableceAmpliacion },
  -- a8
  { id := "8.n1", modalidad := .derecho, destinatario := "las personas trabajadoras",
    texto := "Las personas trabajadoras tienen derecho a solicitar las adaptaciones de la duración y distribución de la jornada de trabajo",
    supuesto := fun s => s.solicitudAdaptacion, conducta := fun s => s.empresaResponde },
  { id := "8.n2", modalidad := .obligacion,
    texto := "Dichas adaptaciones deberán ser razonables y proporcionadas en relación con las necesidades de la persona trabajadora y con las necesidades organizativas o productivas de la empresa.",
    supuesto := fun s => s.adaptacionConcedida, conducta := fun _ => L.razonablesProporcionadas },
  { id := "8.n3", modalidad := .derecho, destinatario := "las personas trabajadoras",
    texto := "las personas trabajadoras tienen derecho a efectuar dicha solicitud hasta que los hijos o hijas cumplan doce años",
    supuesto := fun s => s.solicitudAdaptacion && s.hijosMenoresDoce, conducta := fun s => s.empresaResponde },
  { id := "8.n4", modalidad := .efecto,
    texto := "presumiéndose su concesión si no concurre oposición motivada expresa en este plazo",
    supuesto := fun s => s.plazoNegociacionVencido && !L.oposicionMotivada, conducta := fun _ => true },
  { id := "8.n5", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa, ante la solicitud de la persona trabajadora, abrirá un proceso de negociación con esta",
    supuesto := fun s => s.solicitudAdaptacion && !s.convenioRegulaEjercicio,
    conducta := fun s => s.procesoNegociacionAbierto },
  { id := "8.n6", modalidad := .obligacion,
    texto := "que tendrá que desarrollarse con la máxima celeridad y, en todo caso, durante un periodo máximo de quince días",
    supuesto := fun s => s.procesoNegociacionAbierto, conducta := fun s => s.negociacionDias ≤ 15 },
  { id := "8.n7", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa, por escrito, comunicará la aceptación de la petición",
    supuesto := fun s => s.procesoFinalizado,
    conducta := fun s => s.aceptacionComunicada || s.propuestaAlternativa || s.negativaMotivada },
  { id := "8.n8", modalidad := .obligacion,
    texto := "se motivarán las razones objetivas en las que se sustenta la decisión",
    supuesto := fun s => s.propuestaAlternativa || s.negativaMotivada,
    conducta := fun _ => L.razonesObjetivas },
  { id := "8.n9", modalidad := .derecho, destinatario := "La persona trabajadora",
    texto := "La persona trabajadora tendrá derecho a regresar a la situación anterior a la adaptación",
    supuesto := fun s => s.regresoSolicitado && (s.periodoConcluido || s.causasDecaidas),
    conducta := fun s => s.regresoConcedido },
  { id := "8.n10", modalidad := .prohibicion, destinatario := "la empresa",
    texto := "la empresa sólo podrá denegar el regreso solicitado cuando existan razones objetivas motivadas para ello",
    supuesto := fun s => s.regresoSolicitado && s.deniegaRegreso && !L.razonesObjetivasMotivadas,
    conducta := fun _ => true },
  { id := "8.n11", modalidad := .permiso, destinatario := "la empresa",
    texto := "de concurrir un cambio de circunstancias que así lo justifique, la empresa sólo podrá denegar el regreso solicitado",
    supuesto := fun s => s.regresoSolicitado && s.cambioCircunstancias && L.cambioJustifica,
    conducta := fun s => s.deniegaRegreso },
  -- NO FORMALIZADO: «Lo dispuesto en los párrafos anteriores se entiende, en todo caso,
  -- sin perjuicio de los permisos a los que tenga derecho la persona trabajadora de
  -- acuerdo con lo establecido en los artículos 37 y 48 bis» (remisión a otros preceptos).
  -- ref: ET art. 37, ET art. 48 bis
  -- NO FORMALIZADO: «Las discrepancias … serán resueltas por la jurisdicción social…».
  -- ref: LPL art. 139 (Ley 36/2011)
  -- a9
  { id := "9.n1", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa garantizará el registro diario de jornada",
    supuesto := fun _ => true, conducta := fun s => s.registroDiario },
  { id := "9.n2", modalidad := .obligacion, destinatario := "La empresa",
    texto := "deberá incluir el horario concreto de inicio y finalización de la jornada de trabajo de cada persona trabajadora",
    supuesto := fun s => s.registroDiario, conducta := fun s => s.registroIncluyeHorario },
  { id := "9.n3", modalidad := .obligacion,
    texto := "se organizará y documentará este registro de jornada",
    supuesto := fun _ => true, conducta := fun s => s.registroOrganizado },
  { id := "9.n4", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa conservará los registros a que se refiere este precepto durante cuatro años",
    supuesto := fun _ => true, conducta := fun s => s.conservacionAnios ≥ 4 },
  { id := "9.n5", modalidad := .obligacion,
    texto := "permanecerán a disposición de las personas trabajadoras, de sus representantes legales y de la Inspección de Trabajo y Seguridad Social",
    supuesto := fun s => s.registroDiario, conducta := fun s => s.registrosADisposicion }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- a1
example : veredictoConforme { horasSemanalesPromedio := 41 } = .contradictorio := by decide +kernel
example : veredictoConforme { horasSemanalesPromedio := 40 } = .robusto := by decide +kernel
example : veredictoConforme { jornadaPactada := true } = .robusto := by decide +kernel

-- a2
example : veredictoConforme { distribucionIrregular := true, descansoMinimosRespetados := false }
    = .contradictorio := by decide +kernel
example : veredictoConforme { distribucionIrregular := true, preavisoDias := 3 }
    = .contradictorio := by decide +kernel
example : veredictoConforme
    { distribucionIrregular := true, compensacionPactada := false,
      diferenciasCompensadas := false, mesesParaCompensar := 13 }
    = .contradictorio := by decide +kernel

-- a3
example : veredictoConforme { descansoEntreJornadasHoras := 10 } = .contradictorio := by decide +kernel
example : veredictoConforme { horasOrdinariasDiarias := 10 } = .contradictorio := by decide +kernel
example : veredictoConforme { menorDeDieciocho := true, horasDiariasMenor := 9 }
    = .contradictorio := by decide +kernel

-- a4
example : veredictoConforme { jornadaDiariaContinuadaMinutos := 400, descansoJornadaMinutos := 10 }
    = .contradictorio := by decide +kernel
example : veredictoConforme
    { menorDeDieciocho := true, jornadaDiariaContinuadaMinutos := 300, descansoJornadaMinutos := 20 }
    = .contradictorio := by decide +kernel
example : veredictoConforme { jornadaDiariaContinuadaMinutos := 400, descansoJornadaMinutos := 15 }
    = .robusto := by decide +kernel

-- a5
example : veredictoConforme { enPuestoComienzo := false } = .contradictorio := by decide +kernel
example : veredictoConforme { enPuestoFinal := false } = .contradictorio := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a6
example : veredictoConforme { calendarioElaborado := false } = .contradictorio := by decide +kernel
example : veredictoConforme { calendarioExpuesto := false } = .contradictorio := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a7 (permiso: nunca infringe; conforme en toda lectura)
example : veredictoConforme { gobiernoEstablece := true } = .robusto := by decide +kernel
example : veredictoConforme { gobiernoEstablece := true, gobiernoEstableceAmpliacion := true }
    = .robusto := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a8
example : veredictoConforme { solicitudAdaptacion := true, empresaResponde := false }
    = .contradictorio := by decide +kernel
example : veredictoConforme { adaptacionConcedida := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "8.n4" { plazoNegociacionVencido := true } = .interpretativo := by decide +kernel
example : veredictoConforme { procesoNegociacionAbierto := true, negociacionDias := 20 }
    = .contradictorio := by decide +kernel
example : veredictoConforme { propuestaAlternativa := true } = .interpretativo := by decide +kernel
example : veredictoConforme { regresoSolicitado := true, deniegaRegreso := true }
    = .interpretativo := by decide +kernel

-- a9
example : veredictoConforme { registroDiario := false } = .contradictorio := by decide +kernel
example : veredictoConforme { registroIncluyeHorario := false } = .contradictorio := by decide +kernel
example : veredictoConforme { conservacionAnios := 3 } = .contradictorio := by decide +kernel
example : veredictoConforme { registrosADisposicion := false } = .contradictorio := by decide +kernel

end ET.A34
