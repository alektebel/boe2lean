import LexBOE
/-!
# ET art. 40 — Movilidad geográfica

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador). Dinero en céntimos.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Se formalizan las reglas deónticas y efectos principales; las frases puramente
  procedimentales o de remisión sin contenido deóntico autónomo se omiten.
-/

namespace ET.A40
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de movilidad geográfica. -/
structure Caso where
  -- a1
  hayTraslado : Bool := false
  contratadoEspecificamente : Bool := false
  cambioResidencia : Bool := false
  razonesAlegadas : Bool := false
  decisionTraslado : Bool := false
  notificadoTrabajador : Bool := false
  notificadoRepresentantes : Bool := false
  antelacionDias : Nat := 0
  optaExtincion : Bool := false
  indemnizacionPagada : Bool := false
  compensacionPercibida : Bool := false
  compensacion : Nat := 0
  limitesConvenio : Nat := 0
  disconforme : Bool := false
  impugna : Bool := false
  sentenciaInjustificado : Bool := false
  reincorporado : Bool := false
  trasladosSucesivos : Bool := false
  -- a2
  afectaTotalidadCentro : Bool := false
  ocupacionCentro : Nat := 0
  ocupacionEmpresa : Nat := 0
  trasladosAfectados90d : Nat := 0
  periodoConsultasPrevio : Bool := false
  duracionConsultasDias : Nat := 0
  miembrosComision : Nat := 0
  comunicacionIntencion : Bool := false
  diasConstitucion : Nat := 0
  centroSinRepresentantes : Bool := false
  notificacionAutoridad : Bool := false
  periodoConsultasFinalizado : Bool := false
  notificacionDecisionFinal : Bool := false
  conflictoColectivo : Bool := false
  accionesParalizadas : Bool := false
  -- a3
  conyugeTraslado : Bool := false
  otroConyugeTrabajador : Bool := false
  hayPuestoTrabajo : Bool := false
  trasladoConyugeOtorgado : Bool := false
  -- a4
  victimaProtegida : Bool := false
  obligadaAbandonar : Bool := false
  comunicaVacantes : Bool := false
  reservaPuesto : Bool := true
  duracionReservaDias : Nat := 0
  opcionRegreso : Bool := false
  opcionContinuidad : Bool := false
  opcionExtincion : Bool := false
  indemnizacionExtincion : Bool := false
  -- a5
  trabajadorDiscapacidad : Bool := false
  tratamientoFueraLocalidad : Bool := false
  puestoPreferenteOcupado : Bool := false
  -- a6
  desplazamientoTemporal : Bool := false
  razonesDesplazamiento : Bool := false
  abonandoGastos : Bool := false
  informadoAntelacion : Bool := false
  antelacionDiasDespl : Nat := 0
  duracionDesplDias : Nat := 0
  permisoCuatroDias : Bool := false
  gastosViajeEmpresario : Bool := false
  recurreDesplazamiento : Bool := false
  excedeDoceMeses : Bool := false
  -- a7
  prioridadRepresentantes : Bool := false
  convenioPrioridades : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «que lo justifiquen»: ¿las razones alegadas justifican el traslado? -/
  razonesJustifican : Bool
  /-- a1 «sin que concurran causas nuevas que justifiquen tal actuación» -/
  causasNuevasFraude : Bool
  /-- a2 «de buena fe»: ¿la negociación es de buena fe? -/
  buenaFe : Bool
  /-- a6 «con una antelación suficiente»: ¿la antelación es suficiente? -/
  antelacionSuficiente : Bool
  /-- a7 «trabajadores de otros colectivos»: ¿el convenio favorece a otros colectivos? -/
  otrosColectivos : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].map fun e => ⟨a, b, c, d, e⟩

/-- Umbral de trabajadores afectados según ocupación de la empresa. -/
def umbralAfectados (s : Caso) : Nat :=
  if s.ocupacionEmpresa < 100 then 10
  else if s.ocupacionEmpresa <= 300 then s.ocupacionEmpresa * 10 / 100
  else 30

def normas (L : Lectura) : Normas Caso := [
  -- a1.1
  { id := "1.1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "requerirá la existencia de razones económicas, técnicas, organizativas o de producción que lo justifiquen",
    supuesto := fun s => s.hayTraslado && !s.contratadoEspecificamente && s.cambioResidencia,
    conducta := fun s => s.razonesAlegadas && L.razonesJustifican },
  -- a1.2
  { id := "1.2", modalidad := .obligacion, destinatario := "el empresario",
    texto := "La decisión de traslado deberá ser notificada por el empresario al trabajador, así como a sus representantes legales, con una antelación mínima de treinta días a la fecha de su efectividad",
    supuesto := fun s => s.decisionTraslado,
    conducta := fun s => s.notificadoTrabajador && s.notificadoRepresentantes && 30 <= s.antelacionDias },
  -- a1.3
  { id := "1.3", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tendrá derecho a optar entre el traslado, percibiendo una compensación por gastos, o la extinción de su contrato, percibiendo una indemnización de veinte días de salario por año de servicio",
    supuesto := fun s => s.decisionTraslado && !s.optaExtincion,
    conducta := fun s => s.compensacionPercibida },
  -- a1.4
  { id := "1.4", modalidad := .prohibicion,
    texto := "nunca será inferior a los límites mínimos establecidos en los convenios colectivos",
    supuesto := fun s => s.compensacionPercibida,
    conducta := fun s => s.compensacion < s.limitesConvenio },
  -- a1.5
  { id := "1.5", modalidad := .permiso, destinatario := "el trabajador",
    texto := "podrá impugnarla ante la jurisdicción social",
    supuesto := fun s => s.decisionTraslado && !s.optaExtincion && s.disconforme,
    conducta := fun s => s.impugna },
  -- a1.6
  { id := "1.6", modalidad := .efecto,
    texto := "reconocerá el derecho del trabajador a ser reincorporado al centro de trabajo de origen",
    supuesto := fun s => s.sentenciaInjustificado,
    conducta := fun s => s.reincorporado },
  -- a1.7
  { id := "1.7", modalidad := .nulidad,
    texto := "dichos nuevos traslados se considerarán efectuados en fraude de ley y serán declarados nulos y sin efecto",
    supuesto := fun s => s.trasladosSucesivos && !L.causasNuevasFraude,
    conducta := fun _ => true },
  -- a2.1
  { id := "2.1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "El traslado a que se refiere el apartado anterior deberá ir precedido de un periodo de consultas con los representantes legales de los trabajadores de una duración no superior a quince días",
    supuesto := fun s => s.hayTraslado && (
      (s.afectaTotalidadCentro && 5 < s.ocupacionCentro) ||
      (!s.afectaTotalidadCentro && s.trasladosAfectados90d >= umbralAfectados s)),
    conducta := fun s => s.periodoConsultasPrevio && s.duracionConsultasDias <= 15 },
  -- a2.2
  { id := "2.2", modalidad := .obligacion, destinatario := "la dirección de la empresa",
    texto := "la dirección de la empresa deberá comunicar de manera fehaciente a los trabajadores o a sus representantes su intención de iniciar el procedimiento",
    supuesto := fun s => s.periodoConsultasPrevio,
    conducta := fun s => s.comunicacionIntencion },
  -- a2.3
  { id := "2.3", modalidad := .efecto,
    texto := "El plazo máximo para la constitución de la comisión representativa será de siete días desde la fecha de la referida comunicación",
    supuesto := fun s => s.comunicacionIntencion && !s.centroSinRepresentantes,
    conducta := fun s => s.diasConstitucion <= 7 },
  -- a2.4
  { id := "2.4", modalidad := .efecto,
    texto := "salvo que alguno de los centros de trabajo que vaya a estar afectado por el procedimiento no cuente con representantes legales de los trabajadores, en cuyo caso el plazo será de quince días",
    supuesto := fun s => s.comunicacionIntencion && s.centroSinRepresentantes,
    conducta := fun s => s.diasConstitucion <= 15 },
  -- a2.5
  { id := "2.5", modalidad := .obligacion,
    texto := "La apertura del periodo de consultas y las posiciones de las partes tras su conclusión deberán ser notificadas a la autoridad laboral para su conocimiento",
    supuesto := fun s => s.periodoConsultasPrevio,
    conducta := fun s => s.notificacionAutoridad },
  -- a2.6
  { id := "2.6", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes deberán negociar de buena fe, con vistas a la consecución de un acuerdo",
    supuesto := fun s => s.periodoConsultasPrevio,
    conducta := fun _ => L.buenaFe },
  -- a2.7
  { id := "2.7", modalidad := .obligacion, destinatario := "el empresario",
    texto := "el empresario notificará a los trabajadores su decisión sobre el traslado",
    supuesto := fun s => s.periodoConsultasFinalizado,
    conducta := fun s => s.notificacionDecisionFinal },
  -- a2.8
  { id := "2.8", modalidad := .efecto,
    texto := "La interposición del conflicto paralizará la tramitación de las acciones individuales iniciadas, hasta su resolución",
    supuesto := fun s => s.conflictoColectivo,
    conducta := fun s => s.accionesParalizadas },
  -- a3.1
  { id := "3.1", modalidad := .derecho, destinatario := "el otro cónyuge",
    texto := "tendrá derecho al traslado a la misma localidad, si hubiera puesto de trabajo",
    supuesto := fun s => s.conyugeTraslado && s.otroConyugeTrabajador && s.hayPuestoTrabajo,
    conducta := fun s => s.trasladoConyugeOtorgado },
  -- a4.1
  { id := "4.1", modalidad := .derecho, destinatario := "las personas trabajadoras",
    texto := "tendrán derecho preferente a ocupar otro puesto de trabajo, del mismo grupo profesional o categoría equivalente, que la empresa tenga vacante en cualquier otro de sus centros de trabajo",
    supuesto := fun s => s.victimaProtegida && s.obligadaAbandonar,
    conducta := fun s => s.puestoPreferenteOcupado },
  -- a4.2
  { id := "4.2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa estará obligada a comunicar a las personas trabajadoras las vacantes existentes en dicho momento o las que se pudieran producir en el futuro",
    supuesto := fun s => s.victimaProtegida && s.obligadaAbandonar,
    conducta := fun s => s.comunicaVacantes },
  -- a4.3
  { id := "4.3", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa tendrá la obligación de reservar el puesto de trabajo que anteriormente ocupaban las personas trabajadoras",
    supuesto := fun s => s.victimaProtegida && s.obligadaAbandonar,
    conducta := fun s => s.reservaPuesto },
  -- a4.4
  { id := "4.4", modalidad := .permiso, destinatario := "las personas trabajadoras",
    texto := "las personas trabajadoras podrán optar entre el regreso a su puesto de trabajo anterior o la continuidad en el nuevo, decayendo en este caso la obligación de reserva, o la extinción de su contrato",
    supuesto := fun s => 6 * mes <= s.duracionReservaDias,
    conducta := fun s => s.opcionRegreso || s.opcionContinuidad || s.opcionExtincion },
  -- a5.1
  { id := "5.1", modalidad := .derecho, destinatario := "los trabajadores con discapacidad",
    texto := "tendrán derecho preferente a ocupar otro puesto de trabajo, del mismo grupo profesional, que la empresa tuviera vacante en otro de sus centros de trabajo en una localidad en que sea más accesible dicho tratamiento",
    supuesto := fun s => s.trabajadorDiscapacidad && s.tratamientoFueraLocalidad,
    conducta := fun s => s.puestoPreferenteOcupado },
  -- a6.1
  { id := "6.1", modalidad := .permiso, destinatario := "la empresa",
    texto := "la empresa podrá efectuar desplazamientos temporales de sus trabajadores que exijan que estos residan en población distinta de la de su domicilio habitual",
    supuesto := fun s => s.desplazamientoTemporal,
    conducta := fun s => s.razonesDesplazamiento },
  -- a6.2
  { id := "6.2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "abonando, además de los salarios, los gastos de viaje y las dietas",
    supuesto := fun s => s.desplazamientoTemporal,
    conducta := fun s => s.abonandoGastos },
  -- a6.3
  { id := "6.3", modalidad := .obligacion, destinatario := "la empresa",
    texto := "El trabajador deberá ser informado del desplazamiento con una antelación suficiente a la fecha de su efectividad",
    supuesto := fun s => s.desplazamientoTemporal,
    conducta := fun s => s.informadoAntelacion && L.antelacionSuficiente },
  -- a6.4
  { id := "6.4", modalidad := .prohibicion,
    texto := "que no podrá ser inferior a cinco días laborables en el caso de desplazamientos de duración superior a tres meses",
    supuesto := fun s => s.desplazamientoTemporal && 3 * mes < s.duracionDesplDias,
    conducta := fun s => s.antelacionDiasDespl < 5 },
  -- a6.5
  { id := "6.5", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tendrá derecho a un permiso de cuatro días laborables en su domicilio de origen por cada tres meses de desplazamiento",
    supuesto := fun s => s.desplazamientoTemporal && 3 * mes < s.duracionDesplDias,
    conducta := fun s => s.permisoCuatroDias },
  -- a6.6
  { id := "6.6", modalidad := .obligacion, destinatario := "el empresario",
    texto := "cuyos gastos correrán a cargo del empresario",
    supuesto := fun s => s.desplazamientoTemporal && 3 * mes < s.duracionDesplDias,
    conducta := fun s => s.gastosViajeEmpresario },
  -- a6.7
  { id := "6.7", modalidad := .permiso, destinatario := "el trabajador",
    texto := "podrá recurrir el trabajador en los mismos términos previstos en el apartado 1 para los traslados",
    supuesto := fun s => s.desplazamientoTemporal,
    conducta := fun s => s.recurreDesplazamiento },
  -- a6.8
  { id := "6.8", modalidad := .efecto,
    texto := "Los desplazamientos cuya duración en un periodo de tres años exceda de doce meses tendrán, a todos los efectos, el tratamiento previsto en esta ley para los traslados",
    supuesto := fun s => s.excedeDoceMeses,
    conducta := fun _ => true },
  -- a7.1
  { id := "7.1", modalidad := .derecho, destinatario := "Los representantes legales de los trabajadores",
    texto := "tendrán prioridad de permanencia en los puestos de trabajo a que se refiere este artículo",
    supuesto := fun s => s.hayTraslado,
    conducta := fun s => s.prioridadRepresentantes },
  -- a7.2
  { id := "7.2", modalidad := .permiso,
    texto := "se podrán establecer prioridades de permanencia a favor de trabajadores de otros colectivos",
    supuesto := fun s => s.convenioPrioridades,
    conducta := fun _ => L.otrosColectivos }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoInfringe (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

/-! ## Casos de prueba -/

-- a1: traslado sin razones alegadas → infracción en toda lectura
example : veredictoConforme { hayTraslado := true, cambioResidencia := true, razonesAlegadas := false } = .contradictorio := by decide +kernel

-- a1: contratado específicamente para centros móviles → 1.1 no aplica, conforme
example : veredictoConforme { hayTraslado := true, contratadoEspecificamente := true, cambioResidencia := true, prioridadRepresentantes := true } = .robusto := by decide +kernel

-- a1: fraude de ley por traslados sucesivos → efecto depende de «causas nuevas»
example : veredictoEfecto "1.7" { trasladosSucesivos := true } = .interpretativo := by decide +kernel

-- a2: umbrales cumplidos, sin periodo de consultas → infracción
example : veredictoConforme { hayTraslado := true, prioridadRepresentantes := true, afectaTotalidadCentro := true, ocupacionCentro := 10, periodoConsultasPrevio := false } = .contradictorio := by decide +kernel

-- a2: umbrales no cumplidos → 2.1 no aplica, conforme
example : veredictoConforme { hayTraslado := true, prioridadRepresentantes := true } = .robusto := by decide +kernel

-- a2: negociación de buena fe → depende de L
example : veredictoInfringe "2.6" { hayTraslado := true, prioridadRepresentantes := true, periodoConsultasPrevio := true, comunicacionIntencion := true, notificacionAutoridad := true } = .interpretativo := by decide +kernel

-- a3: cónyuge trabajador, sin otorgar traslado → infracción
example : veredictoConforme { conyugeTraslado := true, otroConyugeTrabajador := true, hayPuestoTrabajo := true, trasladoConyugeOtorgado := false } = .contradictorio := by decide +kernel

-- a3: cónyuge, con traslado otorgado → conforme
example : veredictoConforme { conyugeTraslado := true, otroConyugeTrabajador := true, hayPuestoTrabajo := true, trasladoConyugeOtorgado := true } = .robusto := by decide +kernel

-- a3: sin puesto de trabajo → derecho no aplica
example : veredictoConforme { conyugeTraslado := true, otroConyugeTrabajador := true, hayPuestoTrabajo := false } = .robusto := by decide +kernel

-- a4: víctima obligada a abandonar, sin comunicar vacantes → infracción
example : veredictoConforme { victimaProtegida := true, obligadaAbandonar := true, comunicaVacantes := false } = .contradictorio := by decide +kernel

-- a4: víctima, con vacantes comunicadas y puesto reservado → conforme
example : veredictoConforme { victimaProtegida := true, obligadaAbandonar := true, comunicaVacantes := true, reservaPuesto := true, puestoPreferenteOcupado := true } = .robusto := by decide +kernel

-- a4: opción tras periodo de reserva → conforme
example : veredictoConforme { victimaProtegida := true, obligadaAbandonar := true, comunicaVacantes := true, reservaPuesto := true, puestoPreferenteOcupado := true, duracionReservaDias := 6 * mes, opcionRegreso := true } = .robusto := by decide +kernel

-- a5: trabajador con discapacidad, sin puesto → infracción
example : veredictoConforme { trabajadorDiscapacidad := true, tratamientoFueraLocalidad := true, puestoPreferenteOcupado := false } = .contradictorio := by decide +kernel

-- a5: con puesto → conforme
example : veredictoConforme { trabajadorDiscapacidad := true, tratamientoFueraLocalidad := true, puestoPreferenteOcupado := true } = .robusto := by decide +kernel

-- a5: sin tratamiento fuera de localidad → no aplica
example : veredictoConforme { trabajadorDiscapacidad := true, tratamientoFueraLocalidad := false } = .robusto := by decide +kernel

-- a6: desplazamiento sin abonar gastos → infracción
example : veredictoConforme { desplazamientoTemporal := true, abonandoGastos := false } = .contradictorio := by decide +kernel

-- a6: información con antelación → depende de si es «suficiente»
example : veredictoInfringe "6.3" { desplazamientoTemporal := true, informadoAntelacion := true, abonandoGastos := true, razonesDesplazamiento := true } = .interpretativo := by decide +kernel

-- a6: desplazamiento sin efectos → conforme
example : veredictoConforme { desplazamientoTemporal := false } = .robusto := by decide +kernel

-- a7: prioridad de representantes no otorgada → infracción
example : veredictoConforme { hayTraslado := true, prioridadRepresentantes := false } = .contradictorio := by decide +kernel

-- a7: prioridad otorgada → conforme
example : veredictoConforme { hayTraslado := true, prioridadRepresentantes := true } = .robusto := by decide +kernel

-- a7: sin traslado → 7.1 no aplica
example : veredictoConforme { } = .robusto := by decide +kernel

end ET.A40
