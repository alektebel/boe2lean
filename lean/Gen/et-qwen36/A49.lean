import LexBOE
/-!
# ET art. 49 — Extinción del contrato

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador). El dinero se
  maneja como Bool de pago; no se calculan cuantías.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Se omiten los criterios de valoración de «carga excesiva» y los plazos processuales
  (diez días / tres meses): ver `NO FORMALIZADO` más abajo.
-/

namespace ET.A49
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de extinción del contrato. -/
structure Caso where
  -- 1.a)
  mutuoAcuerdo : Bool := false
  -- 1.b)
  causasConsignadasContrato : Bool := false
  -- 1.c)
  expiracionTiempoConvenido : Bool := false
  finalizacionContrato : Bool := false
  contratoFormativo : Bool := false
  contratoSustitucion : Bool := false
  indemnizacionPagada : Bool := false
  contratoDuracionDeterminada : Bool := false
  duracionContrato : Nat := 0
  plazoMaximoLegal : Nat := 0
  denunciaExpresa : Bool := false
  prorrogaExpresa : Bool := false
  serviciosContinuados : Bool := false
  expiradaDuracionMaxima : Bool := false
  pruebaEnContrario : Bool := false
  contratoSuperiorAnio : Bool := false
  denunciaFormulada : Bool := false
  notificacionAntelacion : Bool := false
  -- 1.d)
  dimision : Bool := false
  preavisoMediado : Bool := false
  -- 1.e) / 1.f)
  muerteTrabajadora : Bool := false
  jubilacionTrabajador : Bool := false
  -- 1.g)
  muerteEmpresario : Bool := false
  jubilacionEmpresario : Bool := false
  incapacidadEmpresario : Bool := false
  extincionPersonalidadJuridica : Bool := false
  abonoUnMesSalario : Bool := false
  tramitesArt51Seguidos : Bool := false
  -- 1.h)
  fuerzaMayorDefinitiva : Bool := false
  fuerzaMayorConstatada : Bool := false
  -- 1.i) … 1.m)
  despidoColectivoFundado : Bool := false
  voluntadTrabajadorIncumplimiento : Bool := false
  despidoTrabajador : Bool := false
  causasObjetivas : Bool := false
  decisionTrabajadoraViolencia : Bool := false
  -- 1.n)
  incapacidadGranAbsolutaOTotal : Bool := false
  ajustesPosibles : Bool := false
  puestoVacanteDisponible : Bool := false
  cambioPuestoRechazado : Bool := false
  resolucionIncapacidadNotificada : Bool := false
  empresaProcedeExtincion : Bool := false
  decisionMotivada : Bool := false
  decisionComunicadaEscrito : Bool := false
  serviciosPrevencionDeterminan : Bool := false
  puestosCompatiblesIdentificados : Bool := false
  -- 2)
  comunicacionDenunciaOPreaviso : Bool := false
  propuestaLiquidacionAcompanada : Bool := false
  firmaReciboFiniquito : Bool := false
  solicitudRepresentante : Bool := false
  constanciaEnRecibo : Bool := false
  empresarioImpidioPresencia : Bool := false
  trabajadorHizoConstar : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- 1.b «salvo que las mismas constituyan abuso de derecho manifiesto por parte del
  empresario»: ¿las causas consignadas constituyen abuso de derecho manifiesto? -/
  abusoManifiesto : Bool
  /-- 1.d «debiendo mediar el preaviso que señalen los convenios colectivos o la costumbre
  del lugar»: ¿el convenio o la costumbre exigen preaviso? -/
  preavisoRegulado : Bool
  /-- 1.l «Por causas objetivas legalmente procedentes»: ¿las causas son legalmente
  procedentes? -/
  causasObjetivasProcedentes : Bool
  /-- 1.n «cuando no sea posible realizar los ajustes razonables por constituir una carga
  excesiva para la empresa»: ¿la carga es excesiva? -/
  cargaExcesiva : Bool
  /-- 1.n «cuando existiendo dicha posibilidad la persona trabajadora rechace el cambio de
  puesto de trabajo adecuadamente propuesto»: ¿el cambio fue adecuadamente propuesto? -/
  cambioAdecuadamentePropuesto : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a =>
    [true, false].flatMap fun b =>
      [true, false].flatMap fun c =>
        [true, false].flatMap fun d =>
          [true, false].map fun e => ⟨a, b, c, d, e⟩

-- NO FORMALIZADO: 1.c (párrafos sobre criterios de «carga excesiva»: coste de adaptación en
-- relación al tamaño de la empresa, paliación mediante ayudas públicas, y baremo de las
-- empresas de menos de 25 personas) son criterios de valoración sin conducta decidible.
-- NO FORMALIZADO: 1.n los plazos de diez días naturales (voluntad de mantener la relación)
-- y de tres meses (ajustes o extinción) son plazos processuales que el marco no modela.

def normas (L : Lectura) : Normas Caso := [
  -- 1.a)
  { id := "1.n1", modalidad := .efecto,
    texto := "Por mutuo acuerdo de las partes.",
    supuesto := fun s => s.mutuoAcuerdo, conducta := fun _ => true },
  -- 1.b)
  { id := "1.n2", modalidad := .efecto,
    texto := "Por las causas consignadas válidamente en el contrato",
    supuesto := fun s => s.causasConsignadasContrato, conducta := fun _ => true },
  { id := "1.n3", modalidad := .efecto, excepcionDe := ["1.n2"],
    texto := "salvo que las mismas constituyan abuso de derecho manifiesto por parte del empresario",
    supuesto := fun s => s.causasConsignadasContrato && L.abusoManifiesto,
    conducta := fun _ => true },
  -- 1.c)
  { id := "1.n4", modalidad := .efecto,
    texto := "Por expiración del tiempo convenido.",
    supuesto := fun s => s.expiracionTiempoConvenido, conducta := fun _ => true },
  { id := "1.n5", modalidad := .derecho, destinatario := "la persona trabajadora",
    texto := "la persona trabajadora tendrá derecho a recibir una indemnización de cuantía equivalente a la parte proporcional de la cantidad que resultaría de abonar doce días de salario por cada año de servicio, o la establecida, en su caso, en la normativa específica que sea de aplicación",
    supuesto := fun s => s.finalizacionContrato, conducta := fun s => s.indemnizacionPagada },
  { id := "1.n6", modalidad := .efecto, excepcionDe := ["1.n5"],
    texto := "excepto en los contratos formativos y el contrato de duración determinada por causa de sustitución",
    supuesto := fun s => s.contratoFormativo || s.contratoSustitucion,
    conducta := fun _ => true },
  { id := "1.n7", modalidad := .efecto,
    texto := "se entenderán prorrogados automáticamente hasta dicho plazo",
    supuesto := fun s => s.contratoDuracionDeterminada && s.plazoMaximoLegal > 0 &&
      s.duracionContrato < s.plazoMaximoLegal && !s.denunciaExpresa && !s.prorrogaExpresa &&
      s.serviciosContinuados,
    conducta := fun _ => true },
  { id := "1.n8", modalidad := .efecto,
    texto := "el contrato se considerará prorrogado tácitamente por tiempo indefinido",
    supuesto := fun s => s.expiradaDuracionMaxima && !s.denunciaExpresa && s.serviciosContinuados,
    conducta := fun _ => true },
  { id := "1.n9", modalidad := .efecto, excepcionDe := ["1.n8"],
    texto := "salvo prueba en contrario que acredite la naturaleza temporal de la prestación",
    supuesto := fun s => s.pruebaEnContrario, conducta := fun _ => true },
  { id := "1.n10", modalidad := .obligacion,
    destinatario := "la parte del contrato que formule la denuncia",
    texto := "la parte del contrato que formule la denuncia está obligada a notificar a la otra la terminación del mismo con una antelación mínima de quince días",
    supuesto := fun s => s.contratoSuperiorAnio && s.denunciaFormulada,
    conducta := fun s => s.notificacionAntelacion },
  -- 1.d)
  { id := "1.n11", modalidad := .efecto,
    texto := "Por dimisión del trabajador",
    supuesto := fun s => s.dimision, conducta := fun _ => true },
  { id := "1.n12", modalidad := .obligacion,
    texto := "debiendo mediar el preaviso que señalen los convenios colectivos o la costumbre del lugar",
    supuesto := fun s => s.dimision && L.preavisoRegulado,
    conducta := fun s => s.preavisoMediado },
  -- 1.e) / 1.f)
  { id := "1.n13", modalidad := .efecto,
    texto := "Por muerte de la persona trabajadora.",
    supuesto := fun s => s.muerteTrabajadora, conducta := fun _ => true },
  { id := "1.n14", modalidad := .efecto,
    texto := "Por jubilación del trabajador.",
    supuesto := fun s => s.jubilacionTrabajador, conducta := fun _ => true },
  -- 1.g)  -- ref: ET art. 44
  { id := "1.n15", modalidad := .efecto,
    texto := "Por muerte, jubilación en los casos previstos en el régimen correspondiente de la Seguridad Social, o incapacidad del empresario, sin perjuicio de lo dispuesto en el artículo 44, o por extinción de la personalidad jurídica del contratante.",
    supuesto := fun s => s.muerteEmpresario || s.jubilacionEmpresario ||
      s.incapacidadEmpresario || s.extincionPersonalidadJuridica,
    conducta := fun _ => true },
  { id := "1.n16", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tendrá derecho al abono de una cantidad equivalente a un mes de salario",
    supuesto := fun s => s.muerteEmpresario || s.jubilacionEmpresario || s.incapacidadEmpresario,
    conducta := fun s => s.abonoUnMesSalario },
  -- ref: ET art. 51
  { id := "1.n17", modalidad := .obligacion,
    texto := "deberán seguirse los trámites del artículo 51",
    supuesto := fun s => s.extincionPersonalidadJuridica,
    conducta := fun s => s.tramitesArt51Seguidos },
  -- 1.h)  -- ref: ET art. 51.7
  { id := "1.n18", modalidad := .efecto,
    texto := "Por fuerza mayor que imposibilite definitivamente la prestación de trabajo",
    supuesto := fun s => s.fuerzaMayorDefinitiva && s.fuerzaMayorConstatada,
    conducta := fun _ => true },
  -- 1.i) … 1.m)
  { id := "1.n19", modalidad := .efecto,
    texto := "Por despido colectivo fundado en causas económicas, técnicas, organizativas o de producción.",
    supuesto := fun s => s.despidoColectivoFundado, conducta := fun _ => true },
  { id := "1.n20", modalidad := .efecto,
    texto := "Por voluntad del trabajador, fundamentada en un incumplimiento contractual del empresario.",
    supuesto := fun s => s.voluntadTrabajadorIncumplimiento, conducta := fun _ => true },
  { id := "1.n21", modalidad := .efecto,
    texto := "Por despido del trabajador.",
    supuesto := fun s => s.despidoTrabajador, conducta := fun _ => true },
  { id := "1.n22", modalidad := .efecto,
    texto := "Por causas objetivas legalmente procedentes.",
    supuesto := fun s => s.causasObjetivas && L.causasObjetivasProcedentes,
    conducta := fun _ => true },
  { id := "1.n23", modalidad := .efecto,
    texto := "Por decisión de la trabajadora que se vea obligada a abandonar definitivamente su puesto de trabajo como consecuencia de ser víctima de violencia de género o de violencia sexual.",
    supuesto := fun s => s.decisionTrabajadoraViolencia, conducta := fun _ => true },
  -- 1.n)  -- ref: ET art. 48.2
  { id := "1.n24", modalidad := .efecto,
    texto := "Por declaración de gran incapacidad, incapacidad permanente absoluta o total de la persona trabajadora",
    supuesto := fun s => s.incapacidadGranAbsolutaOTotal &&
      ((!s.ajustesPosibles && L.cargaExcesiva) || !s.puestoVacanteDisponible ||
       (s.cambioPuestoRechazado && L.cambioAdecuadamentePropuesto)),
    conducta := fun _ => true },
  { id := "1.n25", modalidad := .obligacion,
    texto := "La decisión será motivada",
    supuesto := fun s => s.empresaProcedeExtincion, conducta := fun s => s.decisionMotivada },
  { id := "1.n26", modalidad := .obligacion,
    texto := "deberá comunicarse por escrito a la persona trabajadora",
    supuesto := fun s => s.empresaProcedeExtincion,
    conducta := fun s => s.decisionComunicadaEscrito },
  { id := "1.n27", modalidad := .obligacion, destinatario := "Los servicios de prevención",
    texto := "Los servicios de prevención determinarán, de conformidad con lo establecido en la normativa aplicable y previa consulta con la representación de las personas trabajadoras en materia de prevención de riesgos laborales, el alcance y las características de las medidas de ajuste",
    supuesto := fun s => s.resolucionIncapacidadNotificada,
    conducta := fun s => s.serviciosPrevencionDeterminan },
  { id := "1.n28", modalidad := .obligacion, destinatario := "Los servicios de prevención",
    texto := "identificarán los puestos de trabajo compatibles con la nueva situación de la persona trabajadora",
    supuesto := fun s => s.resolucionIncapacidadNotificada,
    conducta := fun s => s.puestosCompatiblesIdentificados },
  -- 2)
  { id := "2.n1", modalidad := .obligacion, destinatario := "El empresario",
    texto := "deberá acompañar una propuesta del documento de liquidación de las cantidades adeudadas",
    supuesto := fun s => s.comunicacionDenunciaOPreaviso,
    conducta := fun s => s.propuestaLiquidacionAcompanada },
  { id := "2.n2", modalidad := .permiso, destinatario := "El trabajador",
    texto := "podrá solicitar la presencia de un representante legal de los trabajadores",
    supuesto := fun s => s.firmaReciboFiniquito, conducta := fun s => s.solicitudRepresentante },
  { id := "2.n3", modalidad := .obligacion,
    texto := "haciéndose constar en el mismo el hecho de su firma en presencia de un representante legal de los trabajadores, o bien que el trabajador no ha hecho uso de esta posibilidad",
    supuesto := fun s => s.firmaReciboFiniquito, conducta := fun s => s.constanciaEnRecibo },
  { id := "2.n4", modalidad := .permiso, destinatario := "el trabajador",
    texto := "el trabajador podrá hacerlo constar en el propio recibo, a los efectos oportunos",
    supuesto := fun s => s.empresarioImpidioPresencia,
    conducta := fun s => s.trabajadorHizoConstar }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Mutuo acuerdo: la extinción se produce en toda lectura. -/
example : veredictoEfecto "1.n1" { mutuoAcuerdo := true } = .robusto := by decide +kernel

/-- Causas consignadas en el contrato: la extinción depende de si constituyen «abuso de
derecho manifiesto». -/
example : veredictoEfecto "1.n2" { causasConsignadasContrato := true } = .interpretativo := by decide +kernel

/-- Expiración del tiempo convenido: extinción en toda lectura. -/
example : veredictoEfecto "1.n4" { expiracionTiempoConvenido := true } = .robusto := by decide +kernel

/-- Contrato de más de un año con denuncia sin preaviso de quince días: infracción en toda
lectura. -/
example : veredictoConforme
    { contratoSuperiorAnio := true, denunciaFormulada := true, notificacionAntelacion := false }
    = .contradictorio := by decide +kernel

/-- Dimisión sin preaviso: la obligación depende de que el convenio o la costumbre lo exijan. -/
example : veredictoConforme { dimision := true, preavisoMediado := false } = .interpretativo := by decide +kernel

/-- Incapacidad total sin puesto vacante: la extinción se produce en toda lectura (la
segunda condición se cumple siempre). -/
example : veredictoEfecto "1.n24"
    { incapacidadGranAbsolutaOTotal := true, puestoVacanteDisponible := false }
    = .robusto := by decide +kernel

/-- Causas objetivas: la extinción depende de que sean «legalmente procedentes». -/
example : veredictoEfecto "1.n22" { causasObjetivas := true } = .interpretativo := by decide +kernel

/-- Finalización del contrato sin indemnización (ni formativo ni sustitución): infracción
del derecho en toda lectura. -/
example : veredictoConforme
    { finalizacionContrato := true, indemnizacionPagada := false } = .contradictorio := by decide +kernel

/-- El empresario comunica la denuncia pero no acompaña la propuesta de liquidación:
infracción en toda lectura. -/
example : veredictoConforme
    { comunicacionDenunciaOPreaviso := true, propuestaLiquidacionAcompanada := false }
    = .contradictorio := by decide +kernel

/-- Se firma el finiquito sin hacer constar nada: infracción en toda lectura. -/
example : veredictoConforme
    { firmaReciboFiniquito := true, constanciaEnRecibo := false } = .contradictorio := by decide +kernel

/-- Situación neutra: conforme en toda lectura. -/
example : veredictoConforme { } = .robusto := by decide +kernel

end ET.A49
