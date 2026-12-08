import LexBOE
/-!
# ET art. 76 — Reclamaciones en materia electoral

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 12 meses (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* El apartado 4 se descompone en las cinco letras a)–e): el encabezamiento
  «Los árbitros deberán abstenerse y, en su defecto, ser recusados» es la conducta común.
-/

namespace ET.A76
open LexBOE

def mes : Nat := 30
def anio : Nat := 12 * mes

/-- Hechos de una situación de reclamación electoral. -/
structure Caso where
  -- a1
  impugnacionElectoral : Bool := false
  denegacionInscripcion : Bool := false
  viaArbitral : Bool := false
  reclamacionDirectaJurisdiccion : Bool := false
  -- a2
  interesLegitimo : Bool := false
  impugna : Bool := false
  viciosGravesAlteranResultado : Bool := false
  faltaCapacidadOLegitimidad : Bool := false
  discordanciaActa : Bool := false
  faltaCorrelacion : Bool := false
  impugnaActoMesa : Bool := false
  reclamacionDiaLaborableSiguiente : Bool := false
  mesaResolvioDiaHabilPosterior : Bool := false
  excepcionArt742 : Bool := false
  -- a3
  arbitroDesignadoConforme : Bool := false
  acuerdoUnanimeSindicatos : Bool := false
  autoridadEstableceForma : Bool := false
  duracionMandato : Nat := 0            -- días
  mandatoRenovable : Bool := false
  mediosSolicitados : Bool := false
  administracionFacilitaMedios : Bool := false
  -- a4
  interesPersonal : Bool := false
  administradorOServicioLitigioso : Bool := false
  parentesco : Bool := false
  amistadIntimaOManifiesta : Bool := false
  relacionServicio : Bool := false
  serviciosUltimosDosAnios : Bool := false
  arbitroSeAbstiene : Bool := false
  -- a5
  iniciaProcedimientoArbitral : Bool := false
  escritoDirigidoOficina : Bool := false
  diasDesdeHecho : Nat := 0
  impugnaVotacionOPosteriores : Bool := false
  diasDesdeEntradaActas : Nat := 0
  sindicatoSinCandidaturas : Bool := false
  diasDesdeConocimiento : Nat := 0
  procedimientoArbitralEnCurso : Bool := false
  nuevoProcedimientoIniciado : Bool := false
  tramitacionParalizada : Bool := false
  prescripcionInterrumpida : Bool := false
  -- a6
  escritoRecibido : Bool := false
  trasladoDado : Bool := false
  actasPresentadasRegistro : Bool := false
  tramitacionActasSuspendida : Bool := false
  arbitroConvocoPartes : Bool := false
  partesComparecieron : Bool := false
  acuerdoPartesArbitroDistinto : Bool := false
  notificadoOficina : Bool := false
  trasladoNuevoArbitro : Bool := false
  nuevoArbitroContinua : Bool := false
  laudoDictado : Bool := false
  laudoEscrito : Bool := false
  laudoRazonado : Bool := false
  laudoNotificado : Bool := false
  votacionImpugnada : Bool := false
  oficinaResolvioRegistro : Bool := false
  laudoImpugnadoJudicialmente : Bool := false
  pruebasIncluyenPersonacion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «Todos los que tengan interés legítimo»: ¿el interés alegado es legítimo? -/
  interesLegitimo : Bool
  /-- a2 «vicios graves que pudieran afectar a las garantías del proceso electoral y que
  alteren su resultado»: ¿el vicio es «grave»? -/
  viciosGraves : Bool
  /-- a3 «en la medida necesaria para que estos desarrollen sus funciones»: ¿los medios
  solicitados son necesarios? -/
  medidaNecesaria : Bool
  /-- a4 d) «Tener amistad íntima o enemistad manifiesta»: ¿la relación es de amistad
  íntima o de enemistad manifiesta? -/
  amistadIntima : Bool
  /-- a6 «previa práctica de las pruebas procedentes o conformes a derecho»: ¿las pruebas
  son procedentes o conformes a derecho? -/
  pruebasProcedentes : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].map fun e => ⟨a, b, c, d, e⟩

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .efecto,
    texto := "Las impugnaciones en materia electoral se tramitarán conforme al procedimiento arbitral regulado en este artículo",
    supuesto := fun s => s.impugnacionElectoral && !s.denegacionInscripcion,
    conducta := fun s => s.viaArbitral },
  { id := "1.n2", modalidad := .permiso, excepcionDe := ["1.n1"],
    texto := "con excepción de las denegaciones de inscripción, cuyas reclamaciones podrán plantearse directamente ante la jurisdicción social",
    supuesto := fun s => s.denegacionInscripcion,
    conducta := fun s => s.reclamacionDirectaJurisdiccion },
  -- apartado 2
  { id := "2.n1", modalidad := .permiso, destinatario := "Todos los que tengan interés legítimo",
    texto := "Todos los que tengan interés legítimo, incluida la empresa cuando en ella concurra dicho interés, podrán impugnar la elección",
    supuesto := fun s => s.interesLegitimo && L.interesLegitimo,
    conducta := fun s => s.impugna },
  -- La enumeración de motivos se toma como límite material de la impugnación.
  { id := "2.n2", modalidad := .obligacion, destinatario := "quien impugne",
    texto := "fundándose para ello en la existencia de vicios graves que pudieran afectar a las garantías del proceso electoral y que alteren su resultado",
    supuesto := fun s => s.impugna,
    conducta := fun s => (s.viciosGravesAlteranResultado && L.viciosGraves) ||
      s.faltaCapacidadOLegitimidad || s.discordanciaActa || s.faltaCorrelacion },
  { id := "2.n3", modalidad := .obligacion,
    texto := "La impugnación de actos de la mesa electoral requerirá haber efectuado reclamación dentro del día laborable siguiente al acto",
    supuesto := fun s => s.impugnaActoMesa,
    conducta := fun s => s.reclamacionDiaLaborableSiguiente },
  { id := "2.n4", modalidad := .obligacion, destinatario := "la mesa",
    texto := "deberá ser resuelta por la mesa en el posterior día hábil",
    supuesto := fun s => s.impugnaActoMesa,
    conducta := fun s => s.mesaResolvioDiaHabilPosterior },
  -- ref: ET art. 74.2
  { id := "2.n5", modalidad := .efecto, excepcionDe := ["2.n4"],
    texto := "salvo lo previsto en el último párrafo del artículo 74.2",
    supuesto := fun s => s.excepcionArt742,
    conducta := fun _ => true },
  -- apartado 3
  { id := "3.n1", modalidad := .obligacion, destinatario := "los sindicatos más representativos",
    texto := "El árbitro o árbitros serán designados, con arreglo a los principios de neutralidad y profesionalidad, entre licenciados en Derecho, graduados sociales, así como titulados equivalentes, por acuerdo unánime de los sindicatos más representativos",
    supuesto := fun s => s.arbitroDesignadoConforme,
    conducta := fun s => s.acuerdoUnanimeSindicatos },
  { id := "3.n2", modalidad := .obligacion, destinatario := "la autoridad laboral competente",
    excepcionDe := ["3.n1"],
    texto := "Si no existiera acuerdo unánime entre los sindicatos señalados anteriormente, la autoridad laboral competente establecerá la forma de designación",
    supuesto := fun s => s.arbitroDesignadoConforme && !s.acuerdoUnanimeSindicatos,
    conducta := fun s => s.autoridadEstableceForma },
  { id := "3.n3", modalidad := .obligacion,
    texto := "La duración del mandato de los árbitros será de cinco años",
    supuesto := fun s => s.arbitroDesignadoConforme,
    conducta := fun s => s.duracionMandato == 5 * anio },
  { id := "3.n4", modalidad := .permiso,
    texto := "siendo susceptible de renovación",
    supuesto := fun s => s.arbitroDesignadoConforme,
    conducta := fun s => s.mandatoRenovable },
  { id := "3.n5", modalidad := .obligacion, destinatario := "La Administración laboral",
    texto := "La Administración laboral facilitará la utilización de sus medios personales y materiales por los árbitros en la medida necesaria para que estos desarrollen sus funciones",
    supuesto := fun s => s.arbitroDesignadoConforme && s.mediosSolicitados && L.medidaNecesaria,
    conducta := fun s => s.administracionFacilitaMedios },
  -- apartado 4 (encabezamiento: «Los árbitros deberán abstenerse y, en su defecto, ser recusados»)
  { id := "4.n1", modalidad := .obligacion, destinatario := "Los árbitros",
    texto := "Tener interés personal en el asunto de que se trate.",
    supuesto := fun s => s.interesPersonal,
    conducta := fun s => s.arbitroSeAbstiene },
  { id := "4.n2", modalidad := .obligacion, destinatario := "Los árbitros",
    texto := "Ser administrador de sociedad o entidad interesada, o tener cuestión litigiosa con alguna de las partes.",
    supuesto := fun s => s.administradorOServicioLitigioso,
    conducta := fun s => s.arbitroSeAbstiene },
  { id := "4.n3", modalidad := .obligacion, destinatario := "Los árbitros",
    texto := "Tener parentesco de consanguinidad dentro del cuarto grado o de afinidad dentro del segundo",
    supuesto := fun s => s.parentesco,
    conducta := fun s => s.arbitroSeAbstiene },
  { id := "4.n4", modalidad := .obligacion, destinatario := "Los árbitros",
    texto := "Tener amistad íntima o enemistad manifiesta con alguna de las personas mencionadas en la letra c).",
    supuesto := fun s => s.amistadIntimaOManifiesta && L.amistadIntima,
    conducta := fun s => s.arbitroSeAbstiene },
  { id := "4.n5", modalidad := .obligacion, destinatario := "Los árbitros",
    texto := "Tener relación de servicio con persona natural o jurídica interesada directamente en el asunto o haberle prestado en los últimos dos años servicios profesionales de cualquier tipo",
    supuesto := fun s => s.relacionServicio || s.serviciosUltimosDosAnios,
    conducta := fun s => s.arbitroSeAbstiene },
  -- apartado 5
  { id := "5.n1", modalidad := .obligacion,
    texto := "El procedimiento arbitral se iniciará mediante escrito dirigido a la oficina pública dependiente de la autoridad laboral",
    supuesto := fun s => s.iniciaProcedimientoArbitral,
    conducta := fun s => s.escritoDirigidoOficina },
  { id := "5.n2", modalidad := .obligacion,
    texto := "deberá presentarse en un plazo de tres días hábiles, contados desde el siguiente a aquel en que se hubieran producido los hechos o resuelto la reclamación por la mesa",
    supuesto := fun s => s.iniciaProcedimientoArbitral && !s.impugnaVotacionOPosteriores
      && !s.sindicatoSinCandidaturas,
    conducta := fun s => s.diasDesdeHecho <= 3 },
  { id := "5.n3", modalidad := .obligacion,
    texto := "el plazo será de diez días hábiles, contados a partir de la entrada de las actas en la oficina pública dependiente de la autoridad laboral",
    supuesto := fun s => s.iniciaProcedimientoArbitral && s.impugnaVotacionOPosteriores,
    conducta := fun s => s.diasDesdeEntradaActas <= 10 },
  { id := "5.n4", modalidad := .obligacion,
    texto := "los tres días se computarán desde el día en que se conozca el hecho impugnable",
    supuesto := fun s => s.iniciaProcedimientoArbitral && s.sindicatoSinCandidaturas,
    conducta := fun s => s.diasDesdeConocimiento <= 3 },
  { id := "5.n5", modalidad := .efecto,
    texto := "quedará paralizada la tramitación de un nuevo procedimiento arbitral",
    supuesto := fun s => s.procedimientoArbitralEnCurso && s.nuevoProcedimientoIniciado,
    conducta := fun s => s.tramitacionParalizada },
  { id := "5.n6", modalidad := .efecto,
    texto := "El planteamiento del arbitraje interrumpirá los plazos de prescripción",
    supuesto := fun s => s.iniciaProcedimientoArbitral,
    conducta := fun s => s.prescripcionInterrumpida },
  -- apartado 6
  { id := "6.n1", modalidad := .obligacion,
    destinatario := "La oficina pública dependiente de la autoridad laboral",
    texto := "La oficina pública dependiente de la autoridad laboral dará traslado al árbitro del escrito en el día hábil posterior a su recepción",
    supuesto := fun s => s.escritoRecibido,
    conducta := fun s => s.trasladoDado },
  { id := "6.n2", modalidad := .efecto,
    texto := "Si se hubieran presentado actas electorales para registro, se suspenderá su tramitación",
    supuesto := fun s => s.actasPresentadasRegistro,
    conducta := fun s => s.tramitacionActasSuspendida },
  { id := "6.n3", modalidad := .obligacion, destinatario := "el árbitro",
    texto := "el árbitro convocará a las partes interesadas para que comparezcan ante él",
    supuesto := fun s => s.trasladoDado,
    conducta := fun s => s.arbitroConvocoPartes },
  { id := "6.n4", modalidad := .obligacion, destinatario := "las partes interesadas",
    texto := "lo que habrá de tener lugar en los tres días hábiles siguientes",
    supuesto := fun s => s.arbitroConvocoPartes,
    conducta := fun s => s.partesComparecieron },
  { id := "6.n5", modalidad := .obligacion, destinatario := "las partes",
    texto := "lo notificarán a la oficina pública dependiente de la autoridad laboral",
    supuesto := fun s => s.acuerdoPartesArbitroDistinto,
    conducta := fun s => s.notificadoOficina },
  { id := "6.n6", modalidad := .obligacion,
    destinatario := "la oficina pública dependiente de la autoridad laboral",
    texto := "para que dé traslado a este árbitro del expediente administrativo electoral",
    supuesto := fun s => s.acuerdoPartesArbitroDistinto && s.notificadoOficina,
    conducta := fun s => s.trasladoNuevoArbitro },
  { id := "6.n7", modalidad := .efecto,
    texto := "continuando con el mismo el resto del procedimiento",
    supuesto := fun s => s.acuerdoPartesArbitroDistinto && s.trasladoNuevoArbitro,
    conducta := fun s => s.nuevoArbitroContinua },
  { id := "6.n8", modalidad := .obligacion, destinatario := "El árbitro",
    texto := "El árbitro, dentro de los tres días hábiles siguientes a la comparecencia y previa práctica de las pruebas procedentes o conformes a derecho",
    supuesto := fun s => s.partesComparecieron && L.pruebasProcedentes,
    conducta := fun s => s.laudoDictado },
  { id := "6.n9", modalidad := .permiso, destinatario := "El árbitro",
    texto := "podrán incluir la personación en el centro de trabajo y la solicitud de la colaboración necesaria del empresario y las Administraciones Públicas",
    supuesto := fun s => s.partesComparecieron && L.pruebasProcedentes,
    conducta := fun s => s.pruebasIncluyenPersonacion },
  { id := "6.n10", modalidad := .obligacion,
    texto := "El laudo será escrito y razonado",
    supuesto := fun s => s.laudoDictado && s.laudoEscrito,
    conducta := fun s => s.laudoEscrito && s.laudoRazonado },
  { id := "6.n11", modalidad := .obligacion,
    texto := "se notificará a los interesados y a la oficina pública dependiente de la autoridad laboral",
    supuesto := fun s => s.laudoDictado,
    conducta := fun s => s.laudoNotificado },
  { id := "6.n12", modalidad := .obligacion, destinatario := "la oficina",
    texto := "la oficina procederá al registro del acta o a su denegación, según el contenido del laudo",
    supuesto := fun s => s.votacionImpugnada,
    conducta := fun s => s.oficinaResolvioRegistro },
  { id := "6.n13", modalidad := .permiso,
    texto := "El laudo arbitral podrá impugnarse ante el orden jurisdiccional social",
    supuesto := fun s => s.laudoDictado,
    conducta := fun s => s.laudoImpugnadoJudicialmente }
]

-- NO FORMALIZADO: a2 «incluida la empresa cuando en ella concurra dicho interés» — se
-- funde con «interés legítimo» (la empresa es sólo un ejemplo de titular).
-- NO FORMALIZADO: a3 «con arreglo a los principios de neutralidad y profesionalidad» y
-- «atendiendo a los principios de imparcialidad … posibilidad de ser recusados y
-- participación de los sindicatos»: son principios, no hechos decidibles.
-- NO FORMALIZADO: a5 «en el que figurarán los hechos que se tratan de impugnar»: requisito
-- de contenido del escrito, no modelado.
-- NO FORMALIZADO: a6 «A las veinticuatro horas siguientes»: el plazo horario se reduce al
-- hecho de que el árbitro convoque (`arbitroConvocoPartes`).
-- NO FORMALIZADO: a6 «resolviendo en derecho sobre la impugnación del proceso electoral y,
-- en su caso, sobre el registro del acta»: contenido de la decisión, no hecho.

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- a1: impugnación electoral tramitada por vía arbitral: efecto producido. -/
example : veredictoEfecto "1.n1" { impugnacionElectoral := true, viaArbitral := true }
  = .robusto := by decide +kernel

/-- a1: no se tramita por vía arbitral: el efecto no se produce. -/
example : veredictoEfecto "1.n1" { impugnacionElectoral := true, viaArbitral := false }
  = .contradictorio := by decide +kernel

/-- a1: denegación de inscripción: rige la excepción y va directamente a la jurisdicción. -/
example : veredictoConforme
    { impugnacionElectoral := true, denegacionInscripcion := true, viaArbitral := false,
      reclamacionDirectaJurisdiccion := true }
  = .robusto := by decide +kernel

/-- a2: acto de la mesa reclamado y resuelto en el día hábil posterior: conforme. -/
example : veredictoConforme
    { impugnaActoMesa := true, reclamacionDiaLaborableSiguiente := true,
      mesaResolvioDiaHabilPosterior := true }
  = .robusto := by decide +kernel

/-- a2: la mesa no resuelve en el día hábil posterior: infracción. -/
example : veredictoConforme
    { impugnaActoMesa := true, reclamacionDiaLaborableSiguiente := true,
      mesaResolvioDiaHabilPosterior := false }
  = .contradictorio := by decide +kernel

/-- a2: impugnación fundada sólo en «vicios graves»: depende de si el vicio es grave. -/
example : veredictoConforme
    { impugna := true, interesLegitimo := true, viciosGravesAlteranResultado := true }
  = .interpretativo := by decide +kernel

/-- a3: designación por acuerdo unánime, mandato de cinco años: conforme. -/
example : veredictoConforme
    { arbitroDesignadoConforme := true, acuerdoUnanimeSindicatos := true,
      duracionMandato := 5 * anio, mandatoRenovable := true, mediosSolicitados := true,
      administracionFacilitaMedios := true }
  = .robusto := by decide +kernel

/-- a3: sin acuerdo unánime la autoridad laboral sustituye a los sindicatos (n2 excepciona
a n1): conforme. -/
example : veredictoConforme
    { arbitroDesignadoConforme := true, acuerdoUnanimeSindicatos := false,
      autoridadEstableceForma := true, duracionMandato := 5 * anio,
      mandatoRenovable := true, administracionFacilitaMedios := true }
  = .robusto := by decide +kernel

/-- a3: sin acuerdo unánime y sin que la autoridad laboral establezca forma: infracción. -/
example : veredictoConforme
    { arbitroDesignadoConforme := true, acuerdoUnanimeSindicatos := false,
      autoridadEstableceForma := false, duracionMandato := 5 * anio,
      mandatoRenovable := true, administracionFacilitaMedios := true }
  = .contradictorio := by decide +kernel

/-- a3: medios no facilitados: sólo se infringe si «en la medida necesaria» lo exigía. -/
example : veredictoConforme
    { arbitroDesignadoConforme := true, acuerdoUnanimeSindicatos := true,
      duracionMandato := 5 * anio, mandatoRenovable := true, mediosSolicitados := true,
      administracionFacilitaMedios := false }
  = .interpretativo := by decide +kernel

/-- a4: árbitro con interés personal que se abstiene: conforme. -/
example : veredictoConforme { interesPersonal := true, arbitroSeAbstiene := true }
  = .robusto := by decide +kernel

/-- a4: árbitro con interés personal que no se abstiene: infracción. -/
example : veredictoConforme { interesPersonal := true, arbitroSeAbstiene := false }
  = .contradictorio := by decide +kernel

/-- a4: parentesco y relación de servicio sin abstención: infracción de 4.n3 y 4.n5. -/
example : veredictoConforme
    { parentesco := true, relacionServicio := true, arbitroSeAbstiene := false }
  = .contradictorio := by decide +kernel

/-- a4 d): la abstención depende de que exista «amistad íntima o enemistad manifiesta». -/
example : veredictoConforme
    { amistadIntimaOManifiesta := true, arbitroSeAbstiene := false }
  = .interpretativo := by decide +kernel

/-- a5: escrito en plazo de tres días e interrupción de la prescripción: conforme. -/
example : veredictoConforme
    { iniciaProcedimientoArbitral := true, escritoDirigidoOficina := true,
      diasDesdeHecho := 3, prescripcionInterrumpida := true }
  = .robusto := by decide +kernel

/-- a5: escrito presentado al quinto día: fuera de plazo. -/
example : veredictoConforme
    { iniciaProcedimientoArbitral := true, escritoDirigidoOficina := true,
      diasDesdeHecho := 5, prescripcionInterrumpida := true }
  = .contradictorio := by decide +kernel

/-- a5: impugnación de la votación: plazo de diez días desde la entrada de las actas. -/
example : veredictoConforme
    { impugnaVotacionOPosteriores := true, iniciaProcedimientoArbitral := true,
      escritoDirigidoOficina := true, diasDesdeEntradaActas := 10,
      prescripcionInterrumpida := true }
  = .robusto := by decide +kernel

/-- a5: paralización de un nuevo procedimiento arbitral mientras dura el anterior. -/
example : veredictoEfecto "5.n5"
    { procedimientoArbitralEnCurso := true, nuevoProcedimientoIniciado := true,
      tramitacionParalizada := true }
  = .robusto := by decide +kernel

/-- a5: sindicato sin candidaturas: los tres días cuentan desde el conocimiento. -/
example : veredictoConforme
    { sindicatoSinCandidaturas := true, iniciaProcedimientoArbitral := true,
      escritoDirigidoOficina := true, diasDesdeConocimiento := 2,
      prescripcionInterrumpida := true }
  = .robusto := by decide +kernel

/-- a6: procedimiento completo y conforme: traslado, comparecencia, laudo y registro. -/
example : veredictoConforme
    { escritoRecibido := true, trasladoDado := true, arbitroConvocoPartes := true,
      partesComparecieron := true, laudoDictado := true, laudoEscrito := true,
      laudoRazonado := true, laudoNotificado := true, votacionImpugnada := true,
      oficinaResolvioRegistro := true }
  = .robusto := by decide +kernel

/-- a6: la oficina no da traslado del escrito: infracción. -/
example : veredictoConforme { escritoRecibido := true, trasladoDado := false }
  = .contradictorio := by decide +kernel

/-- a6: actas presentadas para registro cuya tramitación no se suspende. -/
example : veredictoEfecto "6.n2"
    { actasPresentadasRegistro := true, tramitacionActasSuspendida := false }
  = .contradictorio := by decide +kernel

/-- a6: actas presentadas: su tramitación queda suspendida. -/
example : veredictoEfecto "6.n2"
    { actasPresentadasRegistro := true, tramitacionActasSuspendida := true }
  = .robusto := by decide +kernel

/-- a6: las partes designan árbitro distinto y la oficina da traslado: continúa el nuevo. -/
example : veredictoEfecto "6.n7"
    { acuerdoPartesArbitroDistinto := true, notificadoOficina := true,
      trasladoNuevoArbitro := true, nuevoArbitroContinua := true }
  = .robusto := by decide +kernel

/-- a6: sin laudo tras la comparecencia: sólo se infringe si las pruebas eran
«procedentes o conformes a derecho». -/
example : veredictoConforme { partesComparecieron := true, laudoDictado := false }
  = .interpretativo := by decide +kernel

end ET.A76
