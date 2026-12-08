import LexBOE
/-!
# ET art. 47 bis — Mecanismo RED de Flexibilidad y Estabilización del Empleo

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 12 meses (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las frases que son meras referencias a otros artículos o a la normativa de desarrollo
  no se formalizan; se indica en un comentario.
-/

namespace ET.A4_2
open LexBOE

def mes : Nat := 30
def año : Nat := 12 * mes

/-- Hechos de una situación del Mecanismo RED. -/
structure Caso where
  -- a1
  mecanismoActivado : Bool := false
  modalidadCiclica : Bool := false
  modalidadSectorial : Bool := false
  duracionDias : Nat := 0
  numProrrogas : Nat := 0
  coyunturaGeneral : Bool := false
  cambiosSector : Bool := false
  empresaSolicita : Bool := false
  -- a2
  propuestaConjuntaMinisterios : Bool := false
  solicitudConvocatoria : Bool := false
  diasReunion : Nat := 0
  comisionAnaliza : Bool := false
  elevacionConsejoMinistros : Bool := false
  informadaRepresentativos : Bool := false
  decisionIncorporadaAcuerdo : Bool := false
  decisionUsadaComoCausa : Bool := false
  -- a3
  comunicacionRepresentacion : Bool := false
  periodoConsultas : Bool := false
  planRecualificacion : Bool := false
  -- a4
  autoridadRemiteSolicitud : Bool := false
  autoridadRecabaInforme : Bool := false
  diasInforme : Nat := 0
  periodoConsultasConcluido : Bool := false
  diasResolucion : Nat := 0
  pronunciamientoExpreso : Bool := false
  consultaAcuerdo : Bool := false
  autoridadAutoriza : Bool := false
  empresaProcede : Bool := false
  consultaSinAcuerdo : Bool := false
  autoridadDictaResolucion : Bool := false
  situacionConcurre : Bool := false
  autoridadEstima : Bool := false
  -- a5
  trabajadoresCubiertos : Bool := false
  proteccionSocialOtorgada : Bool := false
  colectivoPrioritario : Bool := false
  inspeccionColabora : Bool := false
  inspeccionAccedeDatos : Bool := false
  -- a6
  fondoConstituido : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.b «una coyuntura macroeconómica general que aconseje la adopción de instrumentos
  adicionales de estabilización»: ¿la coyuntura aconseja instrumentos adicionales? -/
  aconsejaInstrumentos : Bool
  /-- a1.b «cambios permanentes»: ¿los cambios del sector son permanentes? -/
  cambiosPermanentes : Bool
  /-- a1.b «necesidades de recualificación y de procesos de transición profesional de las
  personas trabajadoras»: ¿se generan tales necesidades? -/
  generanNecesidades : Bool
  /-- a2 «no serán por sí mismas causas»: ¿la decisión del Consejo de Ministros es por sí
  misma causa para adoptar las medidas? -/
  porSiMismas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .definicion,
    texto := "El Mecanismo RED de Flexibilidad y Estabilización del Empleo es un instrumento de flexibilidad y estabilización del empleo",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "1.n2", modalidad := .permiso, destinatario := "las empresas",
    texto := "permitirá a las empresas la solicitud de medidas de reducción de jornada y suspensión de contratos de trabajo",
    supuesto := fun s => s.mecanismoActivado, conducta := fun s => s.empresaSolicita },
  -- La apreciación de la coyuntura se modela como efecto automático de la modalidad cíclica.
  { id := "1.n3", modalidad := .efecto,
    texto := "Cíclica, cuando se aprecie una coyuntura macroeconómica general que aconseje la adopción de instrumentos adicionales de estabilización",
    supuesto := fun s => s.coyunturaGeneral, conducta := fun _ => L.aconsejaInstrumentos },
  { id := "1.n4", modalidad := .prohibicion,
    texto := "con una duración máxima de un año",
    supuesto := fun s => s.modalidadCiclica, conducta := fun s => s.duracionDias > año },
  -- La apreciación de los cambios sectoriales se modela como efecto automático de la modalidad sectorial.
  { id := "1.n5", modalidad := .efecto,
    texto := "Sectorial, cuando en un determinado sector o sectores de actividad se aprecien cambios permanentes que generen necesidades de recualificación y de procesos de transición profesional de las personas trabajadoras",
    supuesto := fun s => s.cambiosSector, conducta := fun _ => L.cambiosPermanentes && L.generanNecesidades },
  { id := "1.n6", modalidad := .prohibicion,
    texto := "con una duración máxima inicial de un año",
    supuesto := fun s => s.modalidadSectorial, conducta := fun s => s.duracionDias > año },
  { id := "1.n7", modalidad := .prohibicion,
    texto := "la posibilidad de dos prórrogas de seis meses cada una",
    supuesto := fun s => s.modalidadSectorial, conducta := fun s => s.numProrrogas > 2 },
  -- a2
  { id := "2.n1", modalidad := .obligacion,
    destinatario := "las personas titulares de los Ministerios de Trabajo y Economía Social, de Asuntos Económicos y Transformación Digital, y de Inclusión, Seguridad Social y Migraciones",
    texto := "La activación del Mecanismo se realizará a propuesta conjunta de las personas titulares de los Ministerios de Trabajo y Economía Social, de Asuntos Económicos y Transformación Digital, y de Inclusión, Seguridad Social y Migraciones",
    supuesto := fun s => s.mecanismoActivado, conducta := fun s => s.propuestaConjuntaMinisterios },
  { id := "2.n2", modalidad := .permiso,
    destinatario := "las organizaciones sindicales y empresariales más representativas a nivel estatal",
    texto := "las organizaciones sindicales y empresariales más representativas a nivel estatal podrán solicitar a los Ministerios referidos la convocatoria de la Comisión tripartita del Mecanismo RED",
    supuesto := fun s => s.modalidadSectorial, conducta := fun s => s.solicitudConvocatoria },
  { id := "2.n3", modalidad := .obligacion, destinatario := "Esta Comisión",
    texto := "Esta Comisión deberá reunirse en el plazo de quince días desde dicha solicitud",
    supuesto := fun s => s.solicitudConvocatoria, conducta := fun s => s.diasReunion ≤ 15 },
  { id := "2.n4", modalidad := .obligacion, destinatario := "Esta Comisión",
    texto := "analizará la existencia de los cambios referidos en el apartado 1.b), así como la necesidad, en su caso, de elevar una solicitud de activación del Mecanismo RED sectorial al Consejo de Ministros",
    supuesto := fun s => s.solicitudConvocatoria, conducta := fun s => s.comisionAnaliza },
  { id := "2.n5", modalidad := .obligacion,
    texto := "resultará imprescindible informar a las organizaciones sindicales y empresariales más representativas a nivel estatal",
    supuesto := fun s => s.elevacionConsejoMinistros, conducta := fun s => s.informadaRepresentativos },
  { id := "2.n6", modalidad := .prohibicion,
    texto := "La decisión y las consideraciones que se incorporen al Acuerdo del Consejo de Ministros no serán por sí mismas causas para la adopción en el ámbito empresarial de las medidas previstas en esta norma en relación con el empleo o las condiciones de trabajo",
    supuesto := fun s => s.decisionIncorporadaAcuerdo,
    conducta := fun s => s.decisionUsadaComoCausa && L.porSiMismas },
  -- a3
  { id := "3.n1", modalidad := .permiso, destinatario := "las empresas",
    texto := "las empresas podrán solicitar voluntariamente a la autoridad laboral la reducción de la jornada o la suspensión de los contratos de trabajo",
    supuesto := fun s => s.mecanismoActivado, conducta := fun s => s.empresaSolicita },
  { id := "3.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "El procedimiento se iniciará mediante solicitud por parte de la empresa dirigida a la autoridad laboral competente y comunicación simultánea a la representación de las personas trabajadoras",
    supuesto := fun s => s.empresaSolicita, conducta := fun s => s.comunicacionRepresentacion },
  -- ref: ET art. 47.5 y 47.3 (tramitación del procedimiento y periodo de consultas)
  { id := "3.n3", modalidad := .obligacion,
    texto := "previo desarrollo de un periodo de consultas en los términos regulados en el 47.3, con las particularidades recogidas en este artículo",
    supuesto := fun s => s.empresaSolicita, conducta := fun s => s.periodoConsultas },
  { id := "3.n4", modalidad := .obligacion,
    texto := "En el caso de la modalidad sectorial, además, la solicitud deberá ir acompañada de un plan de recualificación de las personas afectadas",
    supuesto := fun s => s.modalidadSectorial && s.empresaSolicita, conducta := fun s => s.planRecualificacion },
  -- a4
  { id := "4.n1", modalidad := .obligacion, destinatario := "La autoridad laboral",
    texto := "La autoridad laboral deberá remitir el contenido de la solicitud empresarial a la Inspección de Trabajo y Seguridad Social",
    supuesto := fun s => s.empresaSolicita, conducta := fun s => s.autoridadRemiteSolicitud },
  { id := "4.n2", modalidad := .obligacion, destinatario := "La autoridad laboral",
    texto := "recabar informe preceptivo de esta sobre la concurrencia de los requisitos correspondientes",
    supuesto := fun s => s.empresaSolicita, conducta := fun s => s.autoridadRecabaInforme },
  { id := "4.n3", modalidad := .obligacion,
    texto := "Este informe será evacuado en el improrrogable plazo de siete días desde la notificación de inicio por parte de la empresa a la autoridad laboral",
    supuesto := fun s => s.autoridadRecabaInforme, conducta := fun s => s.diasInforme ≤ 7 },
  { id := "4.n4", modalidad := .obligacion, destinatario := "La autoridad laboral",
    texto := "La autoridad laboral procederá a dictar resolución en el plazo de siete días naturales a partir de la comunicación de la conclusión del periodo de consultas",
    supuesto := fun s => s.periodoConsultasConcluido, conducta := fun s => s.diasResolucion ≤ 7 },
  { id := "4.n5", modalidad := .efecto,
    texto := "Si transcurrido dicho plazo no hubiera recaído pronunciamiento expreso, se entenderá autorizada la medida",
    supuesto := fun s => s.periodoConsultasConcluido && s.diasResolucion > 7,
    conducta := fun s => !s.pronunciamientoExpreso },
  { id := "4.n6", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "Cuando el período de consultas concluya con acuerdo, la autoridad laboral autorizará la aplicación del mecanismo",
    supuesto := fun s => s.consultaAcuerdo, conducta := fun s => s.autoridadAutoriza },
  { id := "4.n7", modalidad := .permiso, destinatario := "la empresa",
    texto := "pudiendo la empresa proceder a las reducciones de jornada o suspensiones de contrato en las condiciones acordadas",
    supuesto := fun s => s.consultaAcuerdo && s.autoridadAutoriza, conducta := fun s => s.empresaProcede },
  { id := "4.n8", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "Cuando el período de consultas concluya sin acuerdo, la autoridad laboral dictará resolución estimando o desestimando la solicitud empresarial",
    supuesto := fun s => s.consultaSinAcuerdo, conducta := fun s => s.autoridadDictaResolucion },
  { id := "4.n9", modalidad := .obligacion, destinatario := "La autoridad laboral",
    texto := "La autoridad laboral estimará la solicitud en caso de entender que de la documentación aportada se deduce que la situación cíclica o sectorial temporal concurre en la empresa en los términos previstos en este artículo",
    supuesto := fun s => s.consultaSinAcuerdo && s.situacionConcurre, conducta := fun s => s.autoridadEstima },
  -- a5
  -- NO FORMALIZADO: a5.a) «Las previsiones recogidas en el artículo 47.4 y 7» (mera remisión).
  { id := "5.n1", modalidad := .derecho,
    destinatario := "Las personas trabajadoras cubiertas por un Mecanismo RED",
    texto := "Las personas trabajadoras cubiertas por un Mecanismo RED se beneficiarán de las medidas en materia de protección social previstas en la disposición adicional cuadragésima primera del texto refundido de la Ley General de la Seguridad Social",
    supuesto := fun s => s.trabajadoresCubiertos, conducta := fun s => s.proteccionSocialOtorgada },
  { id := "5.n2", modalidad := .derecho,
    destinatario := "Las personas trabajadoras cubiertas por un Mecanismo RED",
    texto := "tendrán la consideración de colectivo prioritario para el acceso a las iniciativas de formación del sistema de formación profesional para el empleo en el ámbito laboral",
    supuesto := fun s => s.trabajadoresCubiertos, conducta := fun s => s.colectivoPrioritario },
  { id := "5.n3", modalidad := .obligacion,
    destinatario := "La Inspección de Trabajo y Seguridad Social y el Servicio Público de Empleo Estatal",
    texto := "La Inspección de Trabajo y Seguridad Social y el Servicio Público de Empleo Estatal colaborarán para el desarrollo de actuaciones efectivas de control de la aplicación del Mecanismo",
    supuesto := fun s => s.mecanismoActivado, conducta := fun s => s.inspeccionColabora },
  { id := "5.n4", modalidad := .permiso,
    destinatario := "la Inspección de Trabajo y Seguridad Social",
    texto := "la Inspección de Trabajo y Seguridad Social tendrá acceso a los datos incorporados mediante procedimientos automatizados y aplicaciones que le permitan conocer los extremos relativos a la aplicación de los Mecanismos, las condiciones especiales en materia de cotización a la Seguridad Social para las empresas y prestaciones correspondientes, con el objetivo de desarrollar las debidas actuaciones de control",
    supuesto := fun s => s.mecanismoActivado, conducta := fun s => s.inspeccionAccedeDatos },
  -- a6
  { id := "6.n1", modalidad := .obligacion,
    texto := "Se constituirá como fondo sin personalidad jurídica, adscrito al Ministerio de Trabajo y Economía Social, un Fondo RED de Flexibilidad y Estabilización del Empleo",
    supuesto := fun _ => true, conducta := fun s => s.fondoConstituido }
  -- NO FORMALIZADO: a6.2 (finalidad del Fondo, «en la forma y condiciones previstas en su
  -- normativa de desarrollo») y a6.3 (recursos del Fondo) son enunciados sin conducta
  -- exigible a un destinatario determinado.
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- a1: modalidad cíclica con 400 días excede el máximo de un año. -/
example : veredictoConforme { modalidadCiclica := true, duracionDias := 400 } = .contradictorio := by decide +kernel

/-- a1: modalidad cíclica con exactamente un año es conforme. -/
example : veredictoConforme { modalidadCiclica := true, duracionDias := año } = .robusto := by decide +kernel

/-- a1: modalidad sectorial con tres prórrogas excede las dos previstas. -/
example : veredictoConforme { modalidadSectorial := true, numProrrogas := 3 } = .contradictorio := by decide +kernel

/-- a1: la apreciación de la coyuntura depende de que «aconseje» instrumentos adicionales. -/
example : veredictoEfecto "1.n3" { coyunturaGeneral := true } = .interpretativo := by decide +kernel

/-- a1: la modalidad sectorial depende de «cambios permanentes» y de «necesidades de recualificación». -/
example : veredictoEfecto "1.n5" { cambiosSector := true } = .interpretativo := by decide +kernel

/-- a2: activación sin propuesta conjunta ministerial infringe. -/
example : veredictoConforme { mecanismoActivado := true, propuestaConjuntaMinisterios := false, inspeccionColabora := true } = .contradictorio := by decide +kernel

/-- a2: activación con propuesta conjunta y colaboración inspectiva es conforme. -/
example : veredictoConforme { mecanismoActivado := true, propuestaConjuntaMinisterios := true, inspeccionColabora := true } = .robusto := by decide +kernel

/-- a2: reunión de la Comisión a los 20 días excede el plazo de quince. -/
example : veredictoConforme { solicitudConvocatoria := true, diasReunion := 20, comisionAnaliza := true } = .contradictorio := by decide +kernel

/-- a2: reunión a los quince días exactos es conforme. -/
example : veredictoConforme { solicitudConvocatoria := true, diasReunion := 15, comisionAnaliza := true } = .robusto := by decide +kernel

/-- a2: usar la decisión del Consejo como causa depende de si es «por sí misma» causa. -/
example : veredictoConforme { decisionIncorporadaAcuerdo := true, decisionUsadaComoCausa := true } = .interpretativo := by decide +kernel

/-- a3: solicitud sin comunicación a la representación ni periodo de consultas infringe. -/
example : veredictoConforme { empresaSolicita := true, comunicacionRepresentacion := false, periodoConsultas := false } = .contradictorio := by decide +kernel

/-- a3: solicitud con comunicación, consultas e informe en plazo es conforme. -/
example : veredictoConforme { empresaSolicita := true, comunicacionRepresentacion := true, periodoConsultas := true, autoridadRemiteSolicitud := true, autoridadRecabaInforme := true, diasInforme := 7 } = .robusto := by decide +kernel

/-- a3: modalidad sectorial sin plan de recualificación infringe. -/
example : veredictoConforme { modalidadSectorial := true, empresaSolicita := true, planRecualificacion := false, comunicacionRepresentacion := true, periodoConsultas := true, autoridadRemiteSolicitud := true, autoridadRecabaInforme := true, diasInforme := 7 } = .contradictorio := by decide +kernel

/-- a3: modalidad sectorial con plan de recualificación es conforme. -/
example : veredictoConforme { modalidadSectorial := true, empresaSolicita := true, planRecualificacion := true, comunicacionRepresentacion := true, periodoConsultas := true, autoridadRemiteSolicitud := true, autoridadRecabaInforme := true, diasInforme := 7 } = .robusto := by decide +kernel

/-- a4: autoridad laboral que no remite la solicitud infringe. -/
example : veredictoConforme { empresaSolicita := true, autoridadRemiteSolicitud := false, comunicacionRepresentacion := true, periodoConsultas := true, autoridadRecabaInforme := true, diasInforme := 7 } = .contradictorio := by decide +kernel

/-- a4: autoridad laboral que remite, recaba informe y cumple el plazo es conforme. -/
example : veredictoConforme { empresaSolicita := true, autoridadRemiteSolicitud := true, autoridadRecabaInforme := true, comunicacionRepresentacion := true, periodoConsultas := true, diasInforme := 7 } = .robusto := by decide +kernel

/-- a4: transcurrido el plazo sin pronunciamiento expreso se entiende autorizada la medida. -/
example : veredictoEfecto "4.n5" { periodoConsultasConcluido := true, diasResolucion := 10, pronunciamientoExpreso := false } = .robusto := by decide +kernel

/-- a4: con pronunciamiento expreso no se produce el efecto de autorización. -/
example : veredictoEfecto "4.n5" { periodoConsultasConcluido := true, diasResolucion := 10, pronunciamientoExpreso := true } = .contradictorio := by decide +kernel

/-- a4: consultas con acuerdo que la autoridad laboral no autoriza infringe. -/
example : veredictoConforme { consultaAcuerdo := true, autoridadAutoriza := false } = .contradictorio := by decide +kernel

/-- a4: consultas sin acuerdo y situación que concurre que la autoridad no estima infringe. -/
example : veredictoConforme { consultaSinAcuerdo := true, situacionConcurre := true, autoridadEstima := false, autoridadDictaResolucion := true } = .contradictorio := by decide +kernel

/-- a5: trabajador cubierto sin protección social infringe su derecho. -/
example : veredictoConforme { trabajadoresCubiertos := true, proteccionSocialOtorgada := false, colectivoPrioritario := true } = .contradictorio := by decide +kernel

/-- a5: trabajador cubierto con protección social y colectivo prioritario es conforme. -/
example : veredictoConforme { trabajadoresCubiertos := true, proteccionSocialOtorgada := true, colectivoPrioritario := true } = .robusto := by decide +kernel

/-- a5: Mecanismo activado sin colaboración de la Inspección infringe. -/
example : veredictoConforme { mecanismoActivado := true, propuestaConjuntaMinisterios := true, inspeccionColabora := false } = .contradictorio := by decide +kernel

/-- a5: Mecanismo activado con colaboración inspectiva es conforme. -/
example : veredictoConforme { mecanismoActivado := true, propuestaConjuntaMinisterios := true, inspeccionColabora := true } = .robusto := by decide +kernel

/-- a6: Fondo no constituido infringe la obligación de constitución. -/
example : veredictoConforme { fondoConstituido := false } = .contradictorio := by decide +kernel

/-- a6: Fondo constituido es conforme. -/
example : veredictoConforme { fondoConstituido := true } = .robusto := by decide +kernel

/-- a6: Fondo constituido con trabajadores cubiertos y derechos atendidos es conforme. -/
example : veredictoConforme { fondoConstituido := true, trabajadoresCubiertos := true, proteccionSocialOtorgada := true, colectivoPrioritario := true } = .robusto := by decide +kernel

end ET.A4_2
