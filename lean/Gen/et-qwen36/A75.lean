import LexBOE
/-!
# ET art. 75 — Votación para delegados y comités de empresa

Modelado:
* Duraciones en días naturales/hábiles según el texto; no aparecen meses.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las normas dirigidas a la oficina pública dependiente de la autoridad laboral se
  formalizan igual que las demás (destinatario copiado del texto).
-/

namespace ET.A75
open LexBOE

/-- Hechos de una situación de votación electoral. -/
structure Caso where
  -- a1
  hayVotacion : Bool := true
  enCentroTrabajo : Bool := true
  duranteJornada : Bool := true
  hayVotoCorreo : Bool := false
  normasCorreoRespetadas : Bool := true
  mediosFacilitados : Bool := true
  -- a2
  votoLibre : Bool := true
  votoSecreto : Bool := true
  votoPersonal : Bool := true
  votoDirecto : Bool := true
  papeletasEnUrnaCerrada : Bool := true
  papeletasIguales : Bool := true
  -- a3
  votacionCelebrada : Bool := false
  recuentoPublico : Bool := true
  lecturaVozAlta : Bool := true
  -- a4
  actaLevantada : Bool := true
  modeloNormalizado : Bool := true
  incluyeIncidencias : Bool := true
  hayIncidencias : Bool := false
  firmadaMesa : Bool := true
  firmadaInterventores : Bool := true
  hayRepresentanteEmpresario : Bool := false
  firmadaRepresentante : Bool := true
  reunionConjunta : Bool := true
  actaGlobalExtendida : Bool := true
  -- a5
  copiasRemitadasEmpresario : Bool := true
  copiasRemitadasInterventores : Bool := true
  copiasRemitadasElectos : Bool := true
  resultadoPublicado : Bool := true
  -- a6
  diasPresentacion : Nat := 0          -- días para presentar el acta (plazo de 3)
  delegacionPorEscrito : Bool := false
  copiaPublicadaInmediata : Bool := true
  sindicatosSolicitan : Bool := false
  copiaEntregada : Bool := true
  trasladoEmpresa : Bool := true
  fechaImpugnacionIndicada : Bool := true
  mantieneDeposito : Bool := true
  -- a7
  actasRegistradas : Bool := true
  copiasAutenticasExpedidas : Bool := true
  sindicatoRequiereCertificacion : Bool := false
  certificacionExpedida : Bool := true
  condicionConsignada : Bool := true
  requierePrecisionConcreta : Bool := false
  certificacionesResultadosExtendidas : Bool := false
  sindicatoSolicitaCertificados : Bool := false
  deniegaRegistro : Bool := false
  actaFueraModelo : Bool := false
  faltaComunicacionPromocion : Bool := false
  faltaFirmaPresidente : Bool := false
  datosImpidenComputo : Bool := false
  requiereSubsanacion : Bool := false
  requerimientoEnPlazo : Bool := true
  requerimientoComunicado : Bool := true
  subsanacionEfectuada : Bool := false
  registroTrasSubsanacion : Bool := true
  plazoSubsanacionVencido : Bool := false
  deniegaEnPlazo : Bool := true
  faltaComunicacionComprobada : Bool := false
  denegacionSinTramite : Bool := true
  comunicacionHecha : Bool := true
  impugnaResolucion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.3 «los medios precisos»: ¿los medios facilitados son los precisos? -/
  mediosPrecisos : Bool
  /-- a4.2 «en su caso»: ¿las incidencias deben incluirse siempre (true) o sólo si las
  hubo (false)? -/
  incidenciasSiempre : Bool
  /-- a7.1 «a los efectos que procedan»: ¿proceden efectos para extender certificaciones
  de resultados? -/
  efectosProcedentes : Bool
  /-- a7.3 «no realizada esta en forma»: ¿la subsanación es suficiente? -/
  subsanacionEnForma : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .obligacion,
    texto := "El acto de la votación se efectuará en el centro o lugar de trabajo y durante la jornada laboral",
    supuesto := fun s => s.hayVotacion,
    conducta := fun s => s.enCentroTrabajo && s.duranteJornada },
  { id := "1.n2", modalidad := .obligacion,
    texto := "teniéndose en cuenta las normas que regulen el voto por correo",
    supuesto := fun s => s.hayVotoCorreo,
    conducta := fun s => s.normasCorreoRespetadas },
  { id := "1.n3", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario facilitará los medios precisos para el normal desarrollo de la votación y de todo el proceso electoral",
    supuesto := fun s => s.hayVotacion,
    conducta := fun s => s.mediosFacilitados && L.mediosPrecisos },
  -- a2
  { id := "2.n1", modalidad := .definicion,
    texto := "El voto será libre, secreto, personal y directo",
    supuesto := fun _ => true,
    conducta := fun s => s.votoLibre && s.votoSecreto && s.votoPersonal && s.votoDirecto },
  { id := "2.n2", modalidad := .obligacion,
    texto := "depositándose las papeletas, que en tamaño, color, impresión y calidad del papel serán de iguales características, en urnas cerradas",
    supuesto := fun s => s.hayVotacion,
    conducta := fun s => s.papeletasEnUrnaCerrada && s.papeletasIguales },
  { id := "2.n3", modalidad := .definicion,
    texto := "las papeletas, que en tamaño, color, impresión y calidad del papel serán de iguales características",
    supuesto := fun _ => true,
    conducta := fun s => s.papeletasIguales },
  -- a3
  { id := "3.n1", modalidad := .obligacion, destinatario := "la mesa electoral",
    texto := "la mesa electoral procederá públicamente al recuento de votos mediante la lectura por el presidente, en voz alta, de las papeletas",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.recuentoPublico && s.lecturaVozAlta },
  -- a4
  { id := "4.n1", modalidad := .obligacion,
    texto := "Del resultado del escrutinio se levantará acta según modelo normalizado",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.actaLevantada && s.modeloNormalizado },
  { id := "4.n2", modalidad := .obligacion,
    texto := "en la que se incluirán las incidencias y protestas habidas en su caso",
    supuesto := fun s => s.actaLevantada,
    conducta := fun s => s.incluyeIncidencias || (!s.hayIncidencias && !L.incidenciasSiempre) },
  { id := "4.n3", modalidad := .obligacion,
    destinatario := "los componentes de la mesa, los interventores y el representante del empresario",
    texto := "el acta será firmada por los componentes de la mesa, los interventores y el representante del empresario",
    supuesto := fun s => s.actaLevantada,
    conducta := fun s => s.firmadaMesa && s.firmadaInterventores &&
      (!s.hayRepresentanteEmpresario || s.firmadaRepresentante) },
  { id := "4.n4", modalidad := .obligacion, destinatario := "las mesas electorales",
    texto := "las mesas electorales de una misma empresa o centro, en reunión conjunta, extenderán el acta del resultado global de la votación",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.reunionConjunta && s.actaGlobalExtendida },
  -- a5
  { id := "5.n1", modalidad := .obligacion, destinatario := "El presidente de la mesa",
    texto := "El presidente de la mesa remitirá copias del acta de escrutinio al empresario y a los interventores de las candidaturas, así como a los representantes electos",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.copiasRemitadasEmpresario && s.copiasRemitadasInterventores &&
      s.copiasRemitadasElectos },
  { id := "5.n2", modalidad := .obligacion,
    texto := "El resultado de la votación se publicará en los tablones de anuncios",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.resultadoPublicado },
  -- a6
  { id := "6.n1", modalidad := .obligacion, destinatario := "el presidente de la mesa",
    texto := "El original del acta, junto con las papeletas de votos nulos o impugnados por los interventores y el acta de constitución de la mesa, serán presentadas en el plazo de tres días a la oficina pública dependiente de la autoridad laboral por el presidente de la mesa",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.diasPresentacion ≤ 3 },
  { id := "6.n2", modalidad := .permiso, destinatario := "el presidente de la mesa",
    texto := "quien podrá delegar por escrito en algún miembro de la mesa",
    supuesto := fun _ => true,
    conducta := fun s => s.delegacionPorEscrito },
  { id := "6.n3", modalidad := .obligacion,
    destinatario := "La oficina pública dependiente de la autoridad laboral",
    texto := "procederá en el inmediato día hábil a la publicación en los tablones de anuncios de una copia del acta",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.copiaPublicadaInmediata },
  { id := "6.n4", modalidad := .obligacion,
    destinatario := "La oficina pública dependiente de la autoridad laboral",
    texto := "entregando copia a los sindicatos que así se lo soliciten",
    supuesto := fun s => s.copiaPublicadaInmediata,
    conducta := fun s => !s.sindicatosSolicitan || s.copiaEntregada },
  { id := "6.n5", modalidad := .obligacion,
    destinatario := "La oficina pública dependiente de la autoridad laboral",
    texto := "dará traslado a la empresa de la presentación en dicha oficina pública del acta correspondiente al proceso electoral que ha tenido lugar en aquella, con indicación de la fecha en que finaliza el plazo para impugnarla",
    supuesto := fun s => s.copiaPublicadaInmediata,
    conducta := fun s => s.trasladoEmpresa && s.fechaImpugnacionIndicada },
  { id := "6.n6", modalidad := .obligacion,
    destinatario := "La oficina pública dependiente de la autoridad laboral",
    texto := "mantendrá el depósito de las papeletas hasta cumplirse los plazos de impugnación",
    supuesto := fun s => s.copiaPublicadaInmediata,
    conducta := fun s => s.mantieneDeposito },
  -- NO FORMALIZADO: a6 «procederá o no al registro de las actas electorales» no fija una
  -- conducta determinada (puede registrar o no), así que no es una obligación ni una
  -- prohibición decidable.
  -- a7
  { id := "7.n1", modalidad := .obligacion,
    destinatario := "la oficina pública dependiente de la autoridad laboral",
    texto := "Corresponde a la oficina pública dependiente de la autoridad laboral el registro de las actas",
    supuesto := fun s => s.votacionCelebrada,
    conducta := fun s => s.actasRegistradas },
  { id := "7.n2", modalidad := .obligacion,
    destinatario := "la oficina pública dependiente de la autoridad laboral",
    texto := "así como la expedición de copias auténticas de las mismas",
    supuesto := fun s => s.actasRegistradas,
    conducta := fun s => s.copiasAutenticasExpedidas },
  -- ref: LO 11/1985, de 2 de agosto, de Libertad Sindical, arts. 6 y 7
  { id := "7.n3", modalidad := .obligacion,
    destinatario := "la oficina pública dependiente de la autoridad laboral",
    texto := "a requerimiento del sindicato interesado, de las certificaciones acreditativas de su capacidad representativa",
    supuesto := fun s => s.actasRegistradas,
    conducta := fun s => !s.sindicatoRequiereCertificacion || s.certificacionExpedida },
  { id := "7.n4", modalidad := .obligacion,
    texto := "Dichas certificaciones consignarán si el sindicato tiene o no la condición de más representativo o representativo",
    supuesto := fun s => s.certificacionExpedida,
    conducta := fun s => s.condicionConsignada },
  { id := "7.n5", modalidad := .efecto, excepcionDe := ["7.n4"],
    texto := "salvo que el ejercicio de las funciones o facultades correspondientes requiera la precisión de la concreta representatividad ostentada",
    supuesto := fun s => s.requierePrecisionConcreta,
    conducta := fun _ => true },
  { id := "7.n6", modalidad := .permiso,
    destinatario := "la oficina pública dependiente de la autoridad laboral",
    texto := "la oficina pública dependiente de la autoridad laboral podrá extender certificaciones de los resultados electorales a las organizaciones sindicales que las soliciten",
    supuesto := fun s => s.sindicatoSolicitaCertificados && L.efectosProcedentes,
    conducta := fun s => s.certificacionesResultadosExtendidas },
  { id := "7.n7", modalidad := .prohibicion,
    texto := "La denegación del registro de un acta por la oficina pública dependiente de la autoridad laboral solo podrá hacerse cuando se trate de actas que no vayan extendidas en el modelo oficial normalizado, falta de comunicación de la promoción electoral a la oficina pública, falta de la firma del presidente de la mesa electoral u omisión o ilegibilidad en las actas de alguno de los datos que impida el cómputo electoral",
    supuesto := fun s => s.deniegaRegistro,
    conducta := fun s => !(s.actaFueraModelo || s.faltaComunicacionPromocion ||
      s.faltaFirmaPresidente || s.datosImpidenComputo) },
  { id := "7.n8", modalidad := .obligacion,
    destinatario := "la oficina pública dependiente de la autoridad laboral",
    texto := "la oficina pública dependiente de la autoridad laboral requerirá, dentro del siguiente día hábil, al presidente de la mesa electoral para que en el plazo de diez días hábiles proceda a la subsanación correspondiente",
    supuesto := fun s => s.deniegaRegistro &&
      (s.actaFueraModelo || s.faltaFirmaPresidente || s.datosImpidenComputo) &&
      !s.faltaComunicacionPromocion,
    conducta := fun s => s.requiereSubsanacion },
  { id := "7.n9", modalidad := .obligacion,
    texto := "Dicho requerimiento será comunicado a los sindicatos que hayan obtenido representación y al resto de las candidaturas",
    supuesto := fun s => s.requiereSubsanacion,
    conducta := fun s => s.requerimientoComunicado },
  { id := "7.n10", modalidad := .obligacion,
    destinatario := "esta oficina pública",
    texto := "Una vez efectuada la subsanación, esta oficina pública procederá al registro del acta electoral correspondiente",
    supuesto := fun s => s.subsanacionEfectuada,
    conducta := fun s => s.registroTrasSubsanacion },
  { id := "7.n11", modalidad := .obligacion,
    destinatario := "la oficina pública dependiente de la autoridad laboral",
    texto := "Transcurrido dicho plazo sin que se haya efectuado la subsanación o no realizada esta en forma, la oficina pública dependiente de la autoridad laboral procederá, en el plazo de diez días hábiles, a denegar el registro, comunicándolo a los sindicatos que hayan obtenido representación y al presidente de la mesa",
    supuesto := fun s => s.plazoSubsanacionVencido,
    conducta := fun s => s.deniegaEnPlazo || L.subsanacionEnForma },
  { id := "7.n12", modalidad := .prohibicion,
    texto := "no cabrá requerimiento de subsanación",
    supuesto := fun s => s.faltaComunicacionPromocion,
    conducta := fun s => s.requiereSubsanacion },
  { id := "7.n13", modalidad := .obligacion, destinatario := "dicha oficina pública",
    texto := "comprobada la falta por dicha oficina pública, esta procederá sin más trámite a la denegación del registro, comunicándolo al presidente de la mesa electoral, a los sindicatos que hayan obtenido representación y al resto de las candidaturas",
    supuesto := fun s => s.faltaComunicacionComprobada,
    conducta := fun s => s.denegacionSinTramite && s.comunicacionHecha },
  { id := "7.n14", modalidad := .permiso,
    texto := "La resolución denegatoria del registro podrá ser impugnada ante el orden jurisdiccional social",
    supuesto := fun _ => true,
    conducta := fun s => s.impugnaResolucion }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoInfringe (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

/-- a1: votación fuera del centro de trabajo: infracción en toda lectura. -/
example : veredictoInfringe "1.n1" { enCentroTrabajo := false } = .robusto := by decide +kernel

/-- a1: medios facilitados; sólo se infringe si «los medios precisos» no lo son. -/
example : veredictoInfringe "1.n3" { mediosFacilitados := true } = .interpretativo := by decide +kernel

/-- a1: votación en el centro y durante jornada: conforme en toda lectura. -/
example : veredictoInfringe "1.n1" { enCentroTrabajo := true } = .contradictorio := by decide +kernel

/-- a2: papeletas fuera de urna cerrada: infracción en toda lectura. -/
example : veredictoInfringe "2.n2" { papeletasEnUrnaCerrada := false } = .robusto := by decide +kernel

/-- a2: papeletas de distintas características: infracción en toda lectura. -/
example : veredictoInfringe "2.n2" { papeletasIguales := false } = .robusto := by decide +kernel

/-- a2: papeletas iguales y en urna cerrada: conforme. -/
example : veredictoInfringe "2.n2" { papeletasEnUrnaCerrada := true, papeletasIguales := true }
  = .contradictorio := by decide +kernel

/-- a3: recuento no público tras la votación: infracción. -/
example : veredictoInfringe "3.n1" { votacionCelebrada := true, recuentoPublico := false }
  = .robusto := by decide +kernel

/-- a3: lectura no en voz alta: infracción. -/
example : veredictoInfringe "3.n1" { votacionCelebrada := true, lecturaVozAlta := false }
  = .robusto := by decide +kernel

/-- a3: sin votación celebrada, no hay recuento que exigir. -/
example : veredictoInfringe "3.n1" { votacionCelebrada := false } = .contradictorio := by decide +kernel

/-- a4: acta sin incidencias habidas: infracción en toda lectura. -/
example : veredictoInfringe "4.n2"
    { actaLevantada := true, incluyeIncidencias := false, hayIncidencias := true }
    = .robusto := by decide +kernel

/-- a4: «en su caso» ambiguo: sin incidencias, ¿deben incluirse siempre? -/
example : veredictoInfringe "4.n2"
    { actaLevantada := true, incluyeIncidencias := false, hayIncidencias := false }
    = .interpretativo := by decide +kernel

/-- a4: acta sin firma de la mesa: infracción. -/
example : veredictoInfringe "4.n3" { actaLevantada := true, firmadaMesa := false }
  = .robusto := by decide +kernel

/-- a5: no se remiten copias al empresario: infracción. -/
example : veredictoInfringe "5.n1"
    { votacionCelebrada := true, copiasRemitadasEmpresario := false } = .robusto := by decide +kernel

/-- a5: resultado no publicado: infracción. -/
example : veredictoInfringe "5.n2"
    { votacionCelebrada := true, resultadoPublicado := false } = .robusto := by decide +kernel

/-- a5: resultado publicado: conforme. -/
example : veredictoInfringe "5.n2"
    { votacionCelebrada := true, resultadoPublicado := true } = .contradictorio := by decide +kernel

/-- a6: presentación fuera del plazo de tres días: infracción. -/
example : veredictoInfringe "6.n1"
    { votacionCelebrada := true, diasPresentacion := 4 } = .robusto := by decide +kernel

/-- a6: presentación exacta en el tercer día: conforme. -/
example : veredictoInfringe "6.n1"
    { votacionCelebrada := true, diasPresentacion := 3 } = .contradictorio := by decide +kernel

/-- a6: sindicato que solicita copia y no se entrega: infracción. -/
example : veredictoInfringe "6.n4"
    { copiaPublicadaInmediata := true, sindicatosSolicitan := true, copiaEntregada := false }
    = .robusto := by decide +kernel

/-- a7: denegación del registro sin causa legal: infracción. -/
example : veredictoInfringe "7.n7" { deniegaRegistro := true } = .robusto := by decide +kernel

/-- a7: requerimiento de subsanación pese a falta de comunicación: prohibido. -/
example : veredictoInfringe "7.n12"
    { faltaComunicacionPromocion := true, requiereSubsanacion := true } = .robusto := by decide +kernel

/-- a7: si se requiere precisión de la representatividad, se exceptúa la consignación
genérica (efecto 7.n5). -/
example : veredictoEfecto "7.n5" { requierePrecisionConcreta := true } = .robusto := by decide +kernel

/-- a7: plazo vencido sin denegar; depende de si la subsanación es «en forma». -/
example : veredictoInfringe "7.n11"
    { plazoSubsanacionVencido := true, deniegaEnPlazo := false } = .interpretativo := by decide +kernel

end ET.A75
