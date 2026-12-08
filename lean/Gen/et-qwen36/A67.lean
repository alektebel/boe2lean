import LexBOE
/-!
# ET art. 67 — Promoción de elecciones y mandato electoral

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Los términos abiertos («en la medida necesaria», «disminuciones significativas»,
  «comunicación fehaciente») son `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* «con precisión» (a1) se modela como hecho (`identificacionPrecisa`): el estándar de
  precisión se toma como dato de la situación, no como término abierto cuantificado.
* Las referencias a la LO 11/1985 y a la LOLS no se formalizan (términos etiquetados).
* El plazo «dentro del siguiente día hábil» (a1) se integra en la obligación de exponer
  preavisos; no se modela como norma autónoma.
-/

namespace ET.A67
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de promoción electoral y mandato. -/
structure Caso where
  -- a1: habilitación para promover
  sindicatoMasRepresentativo : Bool := false
  diezPorCientoRepresentantes : Bool := false
  trabajadoresAcuerdoMayoritario : Bool := false
  promuevenElecciones : Bool := false
  comunicacionEmpresa : Bool := false
  comunicacionOficina : Bool := false
  antelacionDias : Nat := 0
  identificacionPrecisa : Bool := false
  diasHastaInicio : Nat := 0
  oficinaExponePreavisos : Bool := false
  solicitanCopia : Bool := false
  oficinaFacilitaCopias : Bool := false
  accesoRegistros : Bool := false
  acuerdoMayoritarioGeneralizado : Bool := false
  eleccionesGeneralizadas : Bool := false
  acuerdosComunicados : Bool := false
  renovacionPorVencimiento : Bool := false
  diasHastaVencimiento : Nat := 0
  motivoParcial : Bool := false
  eleccionesParciales : Bool := false
  convenioPreveAcomodacion : Bool := false
  disminucionPlantilla : Bool := false
  acomodacionPorAcuerdo : Bool := false
  -- a2: validez
  requisitoIncumplido : Bool := false
  omisionComunicacionEmpresa : Bool := false
  trasladoCopia : Bool := false
  antelacionTrasladoDias : Nat := 0
  renunciaPosterior : Bool := false
  requisitosValidezCumplidos : Bool := false
  desarrolloProceso : Bool := false
  concurrenciaPromotores : Bool := false
  primeraConvocatoriaValida : Bool := false
  mayoriaSindicalOtraFecha : Bool := false
  convocatoriasCumplenRequisitos : Bool := false
  comunicacionFehacienteEnviada : Bool := false
  -- a3: mandato y revocación
  revocacion : Bool := false
  asambleaInstanciaTercio : Bool := false
  mayoriaAbsoluta : Bool := false
  sufragioPersonalLibreDirectoSecreto : Bool := false
  tramitacionConvenioColectivo : Bool := false
  replanteaRevocacion : Bool := false
  diasDesdeRevocacionAnterior : Nat := 0
  -- a4: sustitución
  vacanteComite : Bool := false
  cubreSiguienteLista : Bool := false
  vacanteDelegado : Bool := false
  cubreVotosInmediatamenteInferior : Bool := false
  sustitutoTiempoRestante : Bool := false
  -- a5: comunicación de cambios de mandato
  cambioMandato : Bool := false
  comunicaOficinaYEmpresario : Bool := false
  publicaTablon : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.n2 «en la medida necesaria para llevar a cabo tal promoción en sus respectivos ámbitos». -/
  medidaNecesaria : Bool
  /-- a1.n13/n14 «disminuciones significativas de plantilla». -/
  disminucionSignificativa : Bool
  /-- a2.n6 «comunicación fehaciente». -/
  comunicacionFehaciente : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

/-- ¿El promotor está habilitado para promover elecciones? -/
def habilitado (s : Caso) : Bool :=
  s.sindicatoMasRepresentativo || s.diezPorCientoRepresentantes || s.trabajadoresAcuerdoMayoritario

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .permiso,
    destinatario := "las organizaciones sindicales más representativas, las que cuenten con un mínimo de un diez por ciento de representantes en la empresa o los trabajadores del centro de trabajo por acuerdo mayoritario",
    texto := "Podrán promover elecciones a delegados de personal y miembros de comités de empresa",
    supuesto := habilitado, conducta := fun s => s.promuevenElecciones },
  { id := "1.n2", modalidad := .derecho,
    destinatario := "Los sindicatos con capacidad de promoción de elecciones",
    texto := "tendrán derecho a acceder a los registros de las Administraciones Públicas",
    supuesto := fun s => habilitado s && L.medidaNecesaria,
    conducta := fun s => s.accesoRegistros },
  { id := "1.n3", modalidad := .obligacion, destinatario := "Los promotores",
    texto := "Los promotores comunicarán a la empresa y a la oficina pública dependiente de la autoridad laboral su propósito de celebrar elecciones",
    supuesto := fun s => s.promuevenElecciones,
    conducta := fun s => s.comunicacionEmpresa && s.comunicacionOficina && s.antelacionDias ≥ mes },
  { id := "1.n4", modalidad := .obligacion, destinatario := "los promotores",
    texto := "deberán identificar con precisión la empresa y el centro de trabajo",
    supuesto := fun s => s.promuevenElecciones,
    conducta := fun s => s.identificacionPrecisa },
  { id := "1.n5", modalidad := .definicion,
    texto := "que será la de constitución de la mesa electoral",
    supuesto := fun s => s.promuevenElecciones, conducta := fun _ => true },
  { id := "1.n6", modalidad := .prohibicion,
    texto := "no podrá comenzar antes de un mes ni más allá de tres meses contabilizados a partir del registro de la comunicación",
    supuesto := fun s => s.promuevenElecciones,
    conducta := fun s => s.diasHastaInicio < mes || s.diasHastaInicio > 3 * mes },
  { id := "1.n7", modalidad := .obligacion, destinatario := "Esta oficina pública",
    texto := "expondrá en el tablón de anuncios los preavisos presentados",
    supuesto := fun s => s.comunicacionOficina,
    conducta := fun s => s.oficinaExponePreavisos },
  { id := "1.n8", modalidad := .obligacion, destinatario := "Esta oficina pública",
    texto := "facilitando copia de los mismos a los sindicatos que así lo soliciten",
    supuesto := fun s => s.comunicacionOficina && s.solicitanCopia,
    conducta := fun s => s.oficinaFacilitaCopias },
  -- ref: LO 11/1985, de 2 de agosto, de Libertad Sindical
  { id := "1.n9", modalidad := .permiso,
    texto := "podrá promoverse la celebración de elecciones de manera generalizada",
    supuesto := fun s => s.acuerdoMayoritarioGeneralizado,
    conducta := fun s => s.eleccionesGeneralizadas },
  { id := "1.n10", modalidad := .obligacion,
    texto := "Dichos acuerdos deberán comunicarse a la oficina pública dependiente de la autoridad laboral",
    supuesto := fun s => s.eleccionesGeneralizadas,
    conducta := fun s => s.acuerdosComunicados },
  { id := "1.n11", modalidad := .prohibicion,
    texto := "tal promoción solo podrá efectuarse a partir de la fecha en que falten tres meses para el vencimiento del mandato",
    supuesto := fun s => s.renovacionPorVencimiento && s.promuevenElecciones,
    conducta := fun s => s.diasHastaVencimiento > 3 * mes },
  { id := "1.n12", modalidad := .permiso,
    texto := "Podrán promoverse elecciones parciales",
    supuesto := fun s => s.motivoParcial,
    conducta := fun s => s.eleccionesParciales },
  { id := "1.n13", modalidad := .permiso, destinatario := "Los convenios colectivos",
    texto := "Los convenios colectivos podrán prever lo necesario para acomodar la representación",
    supuesto := fun s => s.disminucionPlantilla && L.disminucionSignificativa,
    conducta := fun s => s.convenioPreveAcomodacion },
  { id := "1.n14", modalidad := .obligacion,
    destinatario := "la empresa y los representantes de los trabajadores",
    texto := "dicha acomodación deberá realizarse por acuerdo entre la empresa y los representantes de los trabajadores",
    supuesto := fun s => s.disminucionPlantilla && L.disminucionSignificativa && !s.convenioPreveAcomodacion,
    conducta := fun s => s.acomodacionPorAcuerdo },
  -- apartado 2
  { id := "2.n1", modalidad := .efecto,
    texto := "determinará la falta de validez del correspondiente proceso electoral",
    supuesto := fun s => s.requisitoIncumplido, conducta := fun _ => true },
  { id := "2.n2", modalidad := .permiso, excepcionDe := ["2.n1"],
    texto := "la omisión de la comunicación a la empresa podrá suplirse por medio del traslado a la misma de una copia",
    supuesto := fun s => s.omisionComunicacionEmpresa && s.trasladoCopia && s.antelacionTrasladoDias ≥ 20,
    conducta := fun s => s.trasladoCopia },
  { id := "2.n3", modalidad := .efecto,
    texto := "no impedirá el desarrollo del proceso electoral",
    supuesto := fun s => s.renunciaPosterior && s.requisitosValidezCumplidos,
    conducta := fun s => s.desarrolloProceso },
  { id := "2.n4", modalidad := .definicion,
    texto := "se considerará válida, a efectos de iniciación del proceso electoral, la primera convocatoria registrada",
    supuesto := fun s => s.concurrenciaPromotores,
    conducta := fun s => s.primeraConvocatoriaValida },
  { id := "2.n5", modalidad := .efecto, excepcionDe := ["2.n4"],
    texto := "la mayoría sindical de la empresa o centro de trabajo con comité de empresa hayan presentado otra fecha distinta, en cuyo caso prevalecerá esta última",
    supuesto := fun s => s.concurrenciaPromotores && s.mayoriaSindicalOtraFecha && s.convocatoriasCumplenRequisitos,
    conducta := fun _ => true },
  { id := "2.n6", modalidad := .obligacion, destinatario := "la promoción",
    texto := "la promoción deberá acompañarse de una comunicación fehaciente",
    supuesto := fun s => s.concurrenciaPromotores && s.mayoriaSindicalOtraFecha && s.convocatoriasCumplenRequisitos,
    conducta := fun s => s.comunicacionFehacienteEnviada && L.comunicacionFehaciente },
  -- apartado 3
  { id := "3.n1", modalidad := .definicion,
    texto := "La duración del mandato de los delegados de personal y de los miembros del comité de empresa será de cuatro años",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "3.n2", modalidad := .definicion,
    texto := "entendiéndose que se mantendrán en funciones en el ejercicio de sus competencias y de sus garantías",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "3.n3", modalidad := .permiso, excepcionDe := ["3.n4"],
    destinatario := "los trabajadores que los hayan elegido",
    texto := "Solamente podrán ser revocados los delegados de personal y miembros del comité",
    supuesto := fun s => s.revocacion && s.asambleaInstanciaTercio && s.mayoriaAbsoluta && s.sufragioPersonalLibreDirectoSecreto,
    conducta := fun s => s.revocacion },
  { id := "3.n4", modalidad := .prohibicion,
    texto := "esta revocación no podrá efectuarse durante la tramitación de un convenio colectivo",
    supuesto := fun s => s.revocacion && s.tramitacionConvenioColectivo,
    conducta := fun s => s.revocacion },
  { id := "3.n5", modalidad := .prohibicion,
    texto := "ni replantearse hasta transcurridos, por lo menos, seis meses",
    supuesto := fun s => s.replanteaRevocacion,
    conducta := fun s => s.diasDesdeRevocacionAnterior < 6 * mes },
  -- apartado 4
  { id := "4.n1", modalidad := .efecto,
    texto := "aquella se cubrirá automáticamente por el trabajador siguiente en la lista a la que pertenezca el sustituido",
    supuesto := fun s => s.vacanteComite,
    conducta := fun s => s.cubreSiguienteLista },
  { id := "4.n2", modalidad := .efecto,
    texto := "se cubrirá automáticamente por el trabajador que hubiera obtenido en la votación un número de votos inmediatamente inferior al último de los elegidos",
    supuesto := fun s => s.vacanteDelegado,
    conducta := fun s => s.cubreVotosInmediatamenteInferior },
  { id := "4.n3", modalidad := .efecto, destinatario := "El sustituto",
    texto := "El sustituto lo será por el tiempo que reste del mandato",
    supuesto := fun s => s.vacanteComite || s.vacanteDelegado,
    conducta := fun s => s.sustitutoTiempoRestante },
  -- apartado 5
  { id := "5.n1", modalidad := .obligacion,
    texto := "se comunicarán a la oficina pública dependiente de la autoridad laboral y al empresario",
    supuesto := fun s => s.cambioMandato,
    conducta := fun s => s.comunicaOficinaYEmpresario },
  { id := "5.n2", modalidad := .obligacion,
    texto := "publicándose asimismo en el tablón de anuncios",
    supuesto := fun s => s.cambioMandato,
    conducta := fun s => s.publicaTablon }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

/-- Promoción sin comunicación ni antelación: infracción en toda lectura. -/
example : veredictoConforme { promuevenElecciones := true } = .contradictorio := by decide +kernel

/-- Promoción con todos los requisitos de a1: conforme en toda lectura. -/
example : veredictoConforme
    { promuevenElecciones := true, comunicacionEmpresa := true, comunicacionOficina := true,
      antelacionDias := 30, identificacionPrecisa := true, diasHastaInicio := 30,
      oficinaExponePreavisos := true } = .robusto := by decide +kernel

/-- Sindicato con acceso negado a registros: depende de si el acceso es «en la medida necesaria». -/
example : veredictoConforme
    { sindicatoMasRepresentativo := true, accesoRegistros := false, promuevenElecciones := false }
    = .interpretativo := by decide +kernel

/-- Incumplimiento de requisito: la falta de validez se produce en toda lectura. -/
example : veredictoEfecto "2.n1" { requisitoIncumplido := true } = .robusto := by decide +kernel

/-- Convocatoria de la mayoría sindical sin comunicación fehaciente: infracción en toda lectura. -/
example : veredictoConforme
    { concurrenciaPromotores := true, mayoriaSindicalOtraFecha := true,
      convocatoriasCumplenRequisitos := true, comunicacionFehacienteEnviada := false }
    = .contradictorio := by decide +kernel

/-- …y con la comunicación enviada, el incumplimiento depende de si es «fehaciente». -/
example : veredictoConforme
    { concurrenciaPromotores := true, mayoriaSindicalOtraFecha := true,
      convocatoriasCumplenRequisitos := true, comunicacionFehacienteEnviada := true }
    = .interpretativo := by decide +kernel

/-- Revocación durante la tramitación de un convenio: prohibida en toda lectura. -/
example : veredictoConforme
    { revocacion := true, tramitacionConvenioColectivo := true } = .contradictorio := by decide +kernel

/-- Revocación cumpliendo asamblea, mayoría y sufragio, sin convenio ni replanteamiento: conforme. -/
example : veredictoConforme
    { revocacion := true, asambleaInstanciaTercio := true, mayoriaAbsoluta := true,
      sufragioPersonalLibreDirectoSecreto := true, tramitacionConvenioColectivo := false,
      replanteaRevocacion := false, diasDesdeRevocacionAnterior := 200 } = .robusto := by decide +kernel

/-- Replantear la revocación antes de seis meses: prohibido en toda lectura. -/
example : veredictoConforme
    { replanteaRevocacion := true, diasDesdeRevocacionAnterior := 0 } = .contradictorio := by decide +kernel

/-- Vacante de comité cubierta por el siguiente de la lista: efecto en toda lectura. -/
example : veredictoEfecto "4.n1"
    { vacanteComite := true, cubreSiguienteLista := true } = .robusto := by decide +kernel

/-- Vacante de delegado cubierta por votos inmediatamente inferiores: efecto en toda lectura. -/
example : veredictoEfecto "4.n2"
    { vacanteDelegado := true, cubreVotosInmediatamenteInferior := true } = .robusto := by decide +kernel

/-- Vacante de comité sin cubrir por la lista: el efecto no se produce en ninguna lectura. -/
example : veredictoEfecto "4.n1" { vacanteComite := true } = .contradictorio := by decide +kernel

/-- Cambio de mandato no comunicado a la oficina y al empresario: infracción en toda lectura. -/
example : veredictoConforme
    { cambioMandato := true, comunicaOficinaYEmpresario := false } = .contradictorio := by decide +kernel

/-- Cambio de mandato comunicado y publicado: conforme en toda lectura. -/
example : veredictoConforme
    { cambioMandato := true, comunicaOficinaYEmpresario := true, publicaTablon := true }
    = .robusto := by decide +kernel

/-- Cambio de mandato comunicado pero no publicado: infracción en toda lectura. -/
example : veredictoConforme
    { cambioMandato := true, comunicaOficinaYEmpresario := true, publicaTablon := false }
    = .contradictorio := by decide +kernel

end ET.A67
