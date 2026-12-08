import LexBOE
/-!
# ET art. 12 — Contrato a tiempo parcial y contrato de relevo

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 365 días (aproximación del formalizador).
* Jornadas en horas semanales; porcentajes en puntos enteros (30 = «treinta por ciento»).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* El apartado 3 está derogado, no se formaliza.
* Las normas «salvo …» llevan `excepcionDe` con el id de la norma que excepcionan.
-/

namespace ET.A12
open LexBOE

def mes : Nat := 30
def anio : Nat := 365

/-- Hechos de una situación del art. 12. -/
structure Caso where
  -- apartado 1
  horasAcordadas : Nat := 0            -- horas semanales acordadas
  contratoParcial : Bool := false
  hayTrabajadorComparable : Bool := false
  trabajoIdentico : Bool := false
  jornadaComparable : Nat := 40        -- horas semanales del comparable
  jornadaConvenio : Nat := 0
  jornadaMaximaLegal : Nat := 40
  -- apartado 2
  modalidadPermitidaLegal : Bool := true
  contratoIndefinido : Bool := false
  contratoDeterminado : Bool := false
  -- apartado 4
  contratoEscrito : Bool := true
  figuranHoras : Bool := true
  pruebaEnContrario : Bool := false
  jornadaPartida : Bool := false
  jornadaDiariaInferior : Bool := false
  interrupciones : Nat := 0
  convenioOtraCosa : Bool := false
  horasExtraordinarias : Bool := false
  supuestoArt353 : Bool := false
  horasOrdinarias : Nat := 0
  horasComplementarias : Nat := 0
  limiteLegalParcial : Nat := 0
  registroJornada : Bool := true
  conservaResumenes : Bool := true
  aniosConservacion : Nat := 4
  mismosDerechos : Bool := true
  ausenciaDiscriminacion : Bool := true
  hayConversion : Bool := false
  conversionImpuesta : Bool := false
  rechazaConversion : Bool := false
  sufreSancion : Bool := false
  medidasCausales : Bool := false
  -- apartado 5
  exigeHorasComplementarias : Bool := false
  pactoComplementarias : Bool := false
  pactoComplementariasExpreso : Bool := false
  pactoEscrito : Bool := false
  jornadaSemanal : Nat := 0
  horasComplementariasPactadas : Nat := 0
  horasOrdinariasContrato : Nat := 0
  convenioPorcentaje : Bool := false
  porcentajeConvenio : Nat := 0
  preavisoDias : Nat := 0
  convenioPreavisoInferior : Bool := false
  rechazaTarea : Bool := false
  consecuenciasDesfavorables : Bool := false
  cancelacionEmpresa : Bool := false
  retribuyeHorasNoRealizadas : Bool := false
  renunciaTrabajador : Bool := false
  preavisoRenunciaDias : Nat := 0
  unAnioDesdeCelebracion : Bool := false
  causaRenuncia : Bool := false
  incumplimientoReglas : Bool := false
  negativaTrabajador : Bool := false
  ofertaHorasVoluntarias : Bool := false
  horasVoluntarias : Nat := 0
  convenioTreintaPorCiento : Bool := false
  negativaVoluntarias : Bool := false
  respetaLimitesJornada : Bool := true
  retribuyeComoOrdinarias : Bool := true
  -- apartado 6
  jubilacionParcialAntes : Bool := false
  contratoRelevo : Bool := false
  relevoIndefinidoCompleto : Bool := false
  relevoVigenteDosAnios : Bool := false
  extincionAntesPlazo : Bool := false
  nuevoContratoRelevo : Bool := false
  relevistaEnDesempleoODeterminado : Bool := false
  correspondenciaBases : Bool := false
  compatibilidadEfectiva : Bool := false
  acumulacionTiempo : Bool := false
  limitacionUso : Bool := false
  -- apartado 7
  jubilacionParcialPosterior : Bool := false
  contratoRelevoPost : Bool := false
  jornadaRelevo : Nat := 0
  jornadaDejadaVacante : Nat := 0
  duracionRelevo : Nat := 0            -- días
  duracionJubilacionParcial : Nat := 0 -- días
  -- apartado 8
  compatiblePension : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.2 «…que realice un trabajo idéntico o similar»: ¿basta un trabajo simplemente
  similar para que el trabajador sea «comparable»? -/
  trabajoSimilar : Bool
  /-- a6/a7 «…u otros periodos de tiempo»: ¿caben en la acumulación periodos distintos de
  días en la semana, semanas en el mes y meses en el año? -/
  otrosPeriodos : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

/-- Jornada a tiempo completo de referencia: el comparable de la empresa (si existe y el
trabajo es idéntico o, según la lectura, similar), en su defecto la del convenio y, en
defecto, la máxima legal. -/
def jornadaCompleta (L : Lectura) (s : Caso) : Nat :=
  if s.hayTrabajadorComparable && (s.trabajoIdentico || L.trabajoSimilar) then s.jornadaComparable
  else if s.jornadaConvenio > 0 then s.jornadaConvenio
  else s.jornadaMaximaLegal

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .definicion,
    texto := "El contrato de trabajo se entenderá celebrado a tiempo parcial cuando se haya acordado la prestación de servicios durante un número de horas al día, a la semana, al mes o al año, inferior a la jornada de trabajo de un trabajador a tiempo completo comparable.",
    supuesto := fun s => s.horasAcordadas < jornadaCompleta L s,
    conducta := fun s => s.contratoParcial },
  { id := "1.n2", modalidad := .definicion,
    texto := "se entenderá por «trabajador a tiempo completo comparable» a un trabajador a tiempo completo de la misma empresa y centro de trabajo, con el mismo tipo de contrato de trabajo y que realice un trabajo idéntico o similar",
    supuesto := fun s => s.hayTrabajadorComparable,
    conducta := fun s => s.trabajoIdentico || L.trabajoSimilar },
  -- NO FORMALIZADO: a1.3 (jornada del convenio o, en su defecto, la máxima legal) se
  -- resuelve dentro de `jornadaCompleta`; es una regla de referencia, no de conducta.

  -- apartado 2
  { id := "2.n1", modalidad := .permiso,
    texto := "El contrato a tiempo parcial podrá concertarse por tiempo indefinido o por duración determinada en los supuestos en los que legalmente se permita la utilización de esta modalidad de contratación.",
    supuesto := fun s => s.contratoParcial && s.modalidadPermitidaLegal,
    conducta := fun s => s.contratoIndefinido || s.contratoDeterminado },

  -- apartado 3: derogado.

  -- apartado 4
  { id := "4.n1", modalidad := .obligacion, destinatario := "El contrato a tiempo parcial",
    texto := "se deberá formalizar necesariamente por escrito",
    supuesto := fun s => s.contratoParcial, conducta := fun s => s.contratoEscrito },
  { id := "4.n2", modalidad := .obligacion, destinatario := "El contrato a tiempo parcial",
    texto := "En el contrato deberá figurar el número de horas ordinarias de trabajo al día, a la semana, al mes o al año contratadas, así como el modo de su distribución según lo previsto en convenio colectivo",
    supuesto := fun s => s.contratoParcial, conducta := fun s => s.figuranHoras },
  { id := "4.n3", modalidad := .efecto,
    texto := "el contrato se presumirá celebrado a jornada completa",
    supuesto := fun s => s.contratoParcial && !(s.contratoEscrito && s.figuranHoras),
    conducta := fun _ => true },
  { id := "4.n4", modalidad := .efecto, excepcionDe := ["4.n3"],
    texto := "salvo prueba en contrario que acredite el carácter parcial de los servicios",
    supuesto := fun s => s.pruebaEnContrario, conducta := fun _ => true },
  { id := "4.n5", modalidad := .prohibicion,
    texto := "solo será posible efectuar una única interrupción en dicha jornada diaria",
    supuesto := fun s => s.jornadaPartida && s.jornadaDiariaInferior,
    conducta := fun s => s.interrupciones > 1 },
  { id := "4.n6", modalidad := .permiso, excepcionDe := ["4.n5"],
    texto := "salvo que se disponga otra cosa mediante convenio colectivo",
    supuesto := fun s => s.convenioOtraCosa, conducta := fun _ => true },
  { id := "4.n7", modalidad := .prohibicion, destinatario := "Los trabajadores a tiempo parcial",
    texto := "no podrán realizar horas extraordinarias",
    supuesto := fun s => s.contratoParcial, conducta := fun s => s.horasExtraordinarias },
  { id := "4.n8", modalidad := .permiso, excepcionDe := ["4.n7"],
    texto := "salvo en los supuestos a los que se refiere el artículo 35.3",
    supuesto := fun s => s.supuestoArt353, conducta := fun _ => true },
  -- ref: ET art. 35.3
  { id := "4.n9", modalidad := .prohibicion,
    texto := "la suma de las horas ordinarias y complementarias, incluidas las previamente pactadas y las voluntarias, no podrá exceder del límite legal del trabajo a tiempo parcial definido en el apartado 1",
    supuesto := fun s => s.contratoParcial,
    conducta := fun s => s.horasOrdinarias + s.horasComplementarias > s.limiteLegalParcial },
  { id := "4.n10", modalidad := .obligacion,
    texto := "la jornada de los trabajadores a tiempo parcial se registrará día a día y se totalizará mensualmente",
    supuesto := fun s => s.contratoParcial, conducta := fun s => s.registroJornada },
  { id := "4.n11", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario deberá conservar los resúmenes mensuales de los registros de jornada durante un periodo mínimo de cuatro años",
    supuesto := fun s => s.contratoParcial,
    conducta := fun s => s.conservaResumenes && s.aniosConservacion >= 4 },
  { id := "4.n12", modalidad := .efecto,
    texto := "En caso de incumplimiento de las referidas obligaciones de registro, el contrato se presumirá celebrado a jornada completa",
    supuesto := fun s => s.contratoParcial && !(s.registroJornada && s.conservaResumenes),
    conducta := fun _ => true },
  { id := "4.n13", modalidad := .efecto, excepcionDe := ["4.n12"],
    texto := "salvo prueba en contrario que acredite el carácter parcial de los servicios",
    supuesto := fun s => s.pruebaEnContrario, conducta := fun _ => true },
  { id := "4.n14", modalidad := .derecho, destinatario := "Las personas trabajadoras a tiempo parcial",
    texto := "tendrán los mismos derechos que los trabajadores a tiempo completo",
    supuesto := fun s => s.contratoParcial, conducta := fun s => s.mismosDerechos },
  { id := "4.n15", modalidad := .obligacion,
    texto := "debiendo garantizarse en todo caso la ausencia de discriminación, tanto directa como indirecta, entre mujeres y hombres",
    supuesto := fun s => s.contratoParcial, conducta := fun s => s.ausenciaDiscriminacion },
  -- NO FORMALIZADO: a4.d «Cuando corresponda en atención a su naturaleza… de manera
  -- proporcional»: el término abierto no deja hecho discernible en el `Caso`.
  { id := "4.n16", modalidad := .prohibicion,
    texto := "no se podrá imponer de forma unilateral o como consecuencia de una modificación sustancial de condiciones de trabajo",
    supuesto := fun s => s.hayConversion, conducta := fun s => s.conversionImpuesta },
  -- ref: ET art. 41.1.a
  { id := "4.n17", modalidad := .prohibicion, destinatario := "El trabajador",
    texto := "El trabajador no podrá ser despedido ni sufrir ningún otro tipo de sanción o efecto perjudicial por el hecho de rechazar esta conversión",
    supuesto := fun s => s.rechazaConversion, conducta := fun s => s.sufreSancion },
  { id := "4.n18", modalidad := .permiso, excepcionDe := ["4.n17"],
    texto := "sin perjuicio de las medidas que, de conformidad con lo dispuesto en los artículos 51 y 52.c), puedan adoptarse por causas económicas, técnicas, organizativas o de producción",
    supuesto := fun s => s.medidasCausales, conducta := fun _ => true },
  -- ref: ET arts. 51 y 52.c
  -- NO FORMALIZADO: a4.f (los convenios colectivos «establecerán medidas…»): el
  -- destinatario no es el sujeto del caso.

  -- apartado 5
  { id := "5.n1", modalidad := .prohibicion, destinatario := "El empresario",
    texto := "El empresario solo podrá exigir la realización de horas complementarias cuando así lo hubiera pactado expresamente con el trabajador",
    supuesto := fun s => s.exigeHorasComplementarias,
    conducta := fun s => !s.pactoComplementariasExpreso },
  { id := "5.n2", modalidad := .obligacion,
    texto := "El pacto se formalizará necesariamente por escrito",
    supuesto := fun s => s.pactoComplementarias, conducta := fun s => s.pactoEscrito },
  { id := "5.n3", modalidad := .prohibicion,
    texto := "Solo se podrá formalizar un pacto de horas complementarias en el caso de contratos a tiempo parcial con una jornada de trabajo no inferior a diez horas semanales en cómputo anual",
    supuesto := fun s => s.pactoComplementarias, conducta := fun s => s.jornadaSemanal < 10 },
  { id := "5.n4", modalidad := .prohibicion,
    texto := "El número de horas complementarias pactadas no podrá exceder del treinta por ciento de las horas ordinarias de trabajo objeto del contrato",
    supuesto := fun s => s.pactoComplementarias,
    conducta := fun s => s.horasComplementariasPactadas * 100 > 30 * s.horasOrdinariasContrato },
  { id := "5.n5", modalidad := .permiso, destinatario := "Los convenios colectivos",
    excepcionDe := ["5.n4"],
    texto := "Los convenios colectivos podrán establecer otro porcentaje máximo",
    supuesto := fun s => s.convenioPorcentaje, conducta := fun _ => true },
  { id := "5.n6", modalidad := .prohibicion,
    texto := "que, en ningún caso, podrá ser inferior al citado treinta por ciento ni exceder del sesenta por ciento de las horas ordinarias contratadas",
    supuesto := fun s => s.convenioPorcentaje,
    conducta := fun s => s.porcentajeConvenio < 30 || s.porcentajeConvenio > 60 },
  { id := "5.n7", modalidad := .obligacion, destinatario := "La persona trabajadora",
    texto := "La persona trabajadora deberá conocer el día y la hora de realización de las horas complementarias pactadas con un preaviso mínimo de tres días",
    supuesto := fun s => s.pactoComplementarias, conducta := fun s => s.preavisoDias >= 3 },
  { id := "5.n8", modalidad := .permiso, excepcionDe := ["5.n7"],
    texto := "salvo que el convenio establezca un plazo de preaviso inferior",
    supuesto := fun s => s.convenioPreavisoInferior, conducta := fun _ => true },
  { id := "5.n9", modalidad := .derecho, destinatario := "la persona trabajadora",
    texto := "la persona trabajadora tendrá derecho a rechazar la tarea asignada sin que ello tenga consecuencias desfavorables",
    supuesto := fun s => s.pactoComplementarias && s.preavisoDias < 3 && !s.convenioPreavisoInferior,
    conducta := fun s => s.rechazaTarea && !s.consecuenciasDesfavorables },
  { id := "5.n10", modalidad := .derecho, destinatario := "la persona trabajadora",
    texto := "la persona trabajadora conservará el derecho a la retribución correspondiente a las horas no realizadas",
    supuesto := fun s => s.cancelacionEmpresa, conducta := fun s => s.retribuyeHorasNoRealizadas },
  { id := "5.n11", modalidad := .permiso, destinatario := "el trabajador",
    texto := "El pacto de horas complementarias podrá quedar sin efecto por renuncia del trabajador, mediante un preaviso de quince días, una vez cumplido un año desde su celebración",
    supuesto := fun s => s.renunciaTrabajador && s.preavisoRenunciaDias >= 15
        && s.unAnioDesdeCelebracion && s.causaRenuncia,
    conducta := fun _ => true },
  -- ref: ET art. 37.6
  { id := "5.n12", modalidad := .efecto,
    texto := "En caso de incumplimiento de tales reglas, la negativa del trabajador a la realización de las horas complementarias, pese a haber sido pactadas, no constituirá conducta laboral sancionable",
    supuesto := fun s => s.incumplimientoReglas && s.negativaTrabajador && s.pactoComplementarias,
    conducta := fun _ => true },
  { id := "5.n13", modalidad := .permiso, destinatario := "el empresario",
    texto := "el empresario podrá, en cualquier momento, ofrecer al trabajador la realización de horas complementarias de aceptación voluntaria",
    supuesto := fun s => s.contratoParcial && s.contratoIndefinido && s.jornadaSemanal >= 10,
    conducta := fun _ => true },
  { id := "5.n14", modalidad := .prohibicion,
    texto := "cuyo número no podrá superar el quince por ciento, ampliables al treinta por ciento por convenio colectivo, de las horas ordinarias objeto del contrato",
    supuesto := fun s => s.ofertaHorasVoluntarias,
    conducta := fun s => s.horasVoluntarias * 100
        > (if s.convenioTreintaPorCiento then 30 else 15) * s.horasOrdinariasContrato },
  { id := "5.n15", modalidad := .efecto,
    texto := "La negativa del trabajador a la realización de estas horas no constituirá conducta laboral sancionable",
    supuesto := fun s => s.negativaVoluntarias, conducta := fun _ => true },
  { id := "5.n16", modalidad := .obligacion,
    texto := "La realización de horas complementarias habrá de respetar, en todo caso, los límites en materia de jornada y descansos establecidos en los artículos 34.3 y 4; 36.1 y 37.1",
    supuesto := fun s => s.horasComplementarias > 0, conducta := fun s => s.respetaLimitesJornada },
  -- ref: ET arts. 34.3 y 4; 36.1 y 37.1
  { id := "5.n17", modalidad := .obligacion,
    texto := "Las horas complementarias efectivamente realizadas se retribuirán como ordinarias",
    supuesto := fun s => s.horasComplementarias > 0, conducta := fun s => s.retribuyeComoOrdinarias },

  -- apartado 6
  { id := "6.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa deberá concertar simultáneamente un contrato de relevo indefinido y a tiempo completo",
    supuesto := fun s => s.jubilacionParcialAntes, conducta := fun s => s.relevoIndefinidoCompleto },
  { id := "6.n2", modalidad := .obligacion,
    texto := "El contrato de relevo deberá mantenerse vigente desde la fecha de efectos de la jubilación parcial hasta, al menos, los dos años posteriores a la extinción de la jubilación parcial",
    supuesto := fun s => s.contratoRelevo, conducta := fun s => s.relevoVigenteDosAnios },
  { id := "6.n3", modalidad := .obligacion, destinatario := "el empresario",
    texto := "el empresario estará obligado a celebrar un nuevo contrato de relevo en los mismos términos del extinguido",
    supuesto := fun s => s.contratoRelevo && s.extincionAntesPlazo,
    conducta := fun s => s.nuevoContratoRelevo },
  { id := "6.n4", modalidad := .efecto, destinatario := "el empresario",
    texto := "En caso de incumplimiento por parte del empresario de la presente obligación será responsable del reintegro de la pensión que haya percibido el pensionista a tiempo parcial",
    supuesto := fun s => s.contratoRelevo && s.extincionAntesPlazo && !s.nuevoContratoRelevo,
    conducta := fun _ => true },
  { id := "6.n5", modalidad := .obligacion,
    texto := "El contrato de relevo se celebrará con un trabajador en situación de desempleo o que tuviese concertado con la empresa un contrato de duración determinada",
    supuesto := fun s => s.contratoRelevo, conducta := fun s => s.relevistaEnDesempleoODeterminado },
  { id := "6.n6", modalidad := .permiso,
    texto := "También podrá celebrarse un contrato fijo-discontinuo en los términos que se establezca reglamentariamente",
    supuesto := fun s => s.contratoRelevo, conducta := fun _ => true },
  { id := "6.n7", modalidad := .permiso,
    texto := "El puesto de trabajo del trabajador relevista podrá ser el mismo o diferente al del trabajador sustituido",
    supuesto := fun s => s.contratoRelevo, conducta := fun _ => true },
  { id := "6.n8", modalidad := .obligacion,
    texto := "deberá existir una correspondencia entre las bases de cotización de ambos",
    supuesto := fun s => s.contratoRelevo, conducta := fun s => s.correspondenciaBases },
  { id := "6.n9", modalidad := .efecto,
    texto := "La compatibilidad efectiva entre trabajo y pensión permitirá la acumulación del tiempo de trabajo en periodos de días en la semana, semanas en el mes, meses en el año u otros periodos de tiempo",
    supuesto := fun s => s.compatibilidadEfectiva && (L.otrosPeriodos || s.acumulacionTiempo),
    conducta := fun _ => true },
  { id := "6.n10", modalidad := .prohibicion,
    texto := "sin que en ningún ámbito se pueda limitar o impedir su uso",
    supuesto := fun s => s.limitacionUso, conducta := fun _ => true },

  -- apartado 7
  { id := "7.n1", modalidad := .permiso,
    texto := "se podrá celebrar un contrato de relevo",
    supuesto := fun s => s.jubilacionParcialPosterior, conducta := fun _ => true },
  { id := "7.n2", modalidad := .obligacion,
    texto := "cuya jornada como mínimo será la dejada vacante por el jubilado parcial",
    supuesto := fun s => s.contratoRelevoPost,
    conducta := fun s => s.jornadaRelevo >= s.jornadaDejadaVacante },
  { id := "7.n3", modalidad := .permiso,
    texto := "Dicho contrato de relevo podrá ser por tiempo indefinido o de duración determinada",
    supuesto := fun s => s.contratoRelevoPost, conducta := fun _ => true },
  { id := "7.n4", modalidad := .obligacion,
    texto := "su duración será coincidente con el tiempo en que se mantenga la jubilación parcial y, en todo caso, con un mínimo de un año",
    supuesto := fun s => s.contratoRelevoPost && s.contratoDeterminado,
    conducta := fun s => s.duracionRelevo >= anio && s.duracionRelevo >= s.duracionJubilacionParcial },
  { id := "7.n5", modalidad := .obligacion,
    texto := "El contrato de relevo se celebrará con un trabajador en situación de desempleo o que tuviese concertado con la empresa un contrato de duración determinada",
    supuesto := fun s => s.contratoRelevoPost, conducta := fun s => s.relevistaEnDesempleoODeterminado },
  { id := "7.n6", modalidad := .permiso,
    texto := "El puesto de trabajo del trabajador relevista podrá ser el mismo o diferente del trabajador sustituido",
    supuesto := fun s => s.contratoRelevoPost, conducta := fun _ => true },
  { id := "7.n7", modalidad := .efecto,
    texto := "La compatibilidad efectiva entre trabajo y pensión permitirá la acumulación del tiempo de trabajo en periodos de días en la semana, semanas en el mes, meses en el año u otros periodos de tiempo",
    supuesto := fun s => s.compatibilidadEfectiva && (L.otrosPeriodos || s.acumulacionTiempo),
    conducta := fun _ => true },
  { id := "7.n8", modalidad := .prohibicion,
    texto := "sin que en ningún ámbito se pueda limitar o impedir su uso",
    supuesto := fun s => s.limitacionUso, conducta := fun _ => true },

  -- apartado 8
  { id := "8.n1", modalidad := .efecto,
    texto := "La ejecución del contrato a tiempo parcial y retribución del jubilado parcial serán compatibles con la pensión que la Seguridad Social reconozca al trabajador en concepto de jubilación parcial.",
    supuesto := fun s => s.contratoParcial, conducta := fun s => s.compatiblePension },
  { id := "8.n2", modalidad := .permiso,
    texto := "El horario de trabajo del trabajador relevista podrá completar el del trabajador sustituido o simultanearse con él.",
    supuesto := fun s => s.contratoRelevo, conducta := fun _ => true },
  { id := "8.n3", modalidad := .permiso, destinatario := "La negociación colectiva",
    texto := "se podrán establecer medidas para impulsar la celebración de contratos de relevo.",
    supuesto := fun _ => true, conducta := fun _ => true }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoConducta (id : String) (s : Caso) : Veredicto :=
  veredicto fun L =>
    match (normas L).find? (fun n => n.id == id) with
    | some n => n.supuesto s && n.conducta s
    | none => false

/-! ## Casos de prueba -/

-- apartado 1
example : veredictoConducta "1.n1" { horasAcordadas := 30, contratoParcial := true } = .robusto := by decide +kernel
example : veredictoConducta "1.n1" { horasAcordadas := 30, contratoParcial := false } = .contradictorio := by decide +kernel
example : veredictoConducta "1.n1"
    { hayTrabajadorComparable := true, trabajoIdentico := false, jornadaComparable := 35,
      horasAcordadas := 37, contratoParcial := true } = .interpretativo := by decide +kernel

-- apartado 2
example : veredictoConforme { contratoParcial := true, contratoIndefinido := true } = .robusto := by decide +kernel
example : veredictoConforme { contratoParcial := true, contratoIndefinido := false, contratoDeterminado := false } = .robusto := by decide +kernel
example : veredictoConforme { contratoParcial := true, modalidadPermitidaLegal := false, contratoIndefinido := true } = .robusto := by decide +kernel

-- apartado 4
example : veredictoConforme { contratoParcial := true, contratoEscrito := false } = .contradictorio := by decide +kernel
example : veredictoConforme { contratoParcial := true, horasExtraordinarias := true } = .contradictorio := by decide +kernel
example : veredictoConforme { contratoParcial := true, horasExtraordinarias := true, supuestoArt353 := true } = .robusto := by decide +kernel
example : veredictoEfecto "4.n3" { contratoParcial := true, contratoEscrito := false } = .robusto := by decide +kernel
example : veredictoEfecto "4.n3" { contratoParcial := true, contratoEscrito := false, pruebaEnContrario := true } = .contradictorio := by decide +kernel

-- apartado 5
example : veredictoConforme
    { pactoComplementarias := true, pactoEscrito := true, pactoComplementariasExpreso := false,
      exigeHorasComplementarias := true, jornadaSemanal := 10, preavisoDias := 3 }
    = .contradictorio := by decide +kernel
example : veredictoConforme
    { pactoComplementarias := true, pactoEscrito := true, pactoComplementariasExpreso := true,
      exigeHorasComplementarias := true, jornadaSemanal := 10, preavisoDias := 3,
      horasComplementariasPactadas := 10, horasOrdinariasContrato := 20 }
    = .contradictorio := by decide +kernel
example : veredictoConforme
    { pactoComplementarias := true, pactoEscrito := true, pactoComplementariasExpreso := true,
      exigeHorasComplementarias := true, jornadaSemanal := 10, preavisoDias := 3,
      horasComplementariasPactadas := 5, horasOrdinariasContrato := 20 }
    = .robusto := by decide +kernel

-- apartado 6
example : veredictoConforme
    { jubilacionParcialAntes := true, relevoIndefinidoCompleto := true, contratoRelevo := true,
      relevoVigenteDosAnios := true, relevistaEnDesempleoODeterminado := true,
      correspondenciaBases := true } = .robusto := by decide +kernel
example : veredictoConforme { jubilacionParcialAntes := true, relevoIndefinidoCompleto := false } = .contradictorio := by decide +kernel
example : veredictoEfecto "6.n4"
    { contratoRelevo := true, extincionAntesPlazo := true, nuevoContratoRelevo := false }
    = .robusto := by decide +kernel
example : veredictoEfecto "6.n9" { compatibilidadEfectiva := true, acumulacionTiempo := false } = .interpretativo := by decide +kernel

-- apartado 7
example : veredictoConforme
    { jubilacionParcialPosterior := true, contratoRelevoPost := true, jornadaRelevo := 20,
      jornadaDejadaVacante := 20, relevistaEnDesempleoODeterminado := true } = .robusto := by decide +kernel
example : veredictoConforme
    { jubilacionParcialPosterior := true, contratoRelevoPost := true, jornadaRelevo := 10,
      jornadaDejadaVacante := 20, relevistaEnDesempleoODeterminado := true } = .contradictorio := by decide +kernel
example : veredictoConforme
    { contratoRelevoPost := true, contratoDeterminado := true, duracionRelevo := 400,
      duracionJubilacionParcial := 100, jornadaRelevo := 20, jornadaDejadaVacante := 20,
      relevistaEnDesempleoODeterminado := true } = .robusto := by decide +kernel

-- apartado 8
example : veredictoEfecto "8.n1" { contratoParcial := true, compatiblePension := true } = .robusto := by decide +kernel
example : veredictoConforme { contratoParcial := true, compatiblePension := false } = .robusto := by decide +kernel
example : veredictoConforme
    { contratoRelevo := true, relevoVigenteDosAnios := true,
      relevistaEnDesempleoODeterminado := true, correspondenciaBases := true }
    = .robusto := by decide +kernel

end ET.A12
