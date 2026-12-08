import LexBOE
/-!
# ET art. 64 — Derechos de información y consulta y competencias

Modelado:
* Plazos en días (10 días para copias de contratos, 15 días para informes); no aparecen
  meses, así que no se define `mes`.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las competencias del a)7 son obligaciones de la comité; los derechos son `.derecho`
  (obligación correlativa del empresario). Las definiciones (a)1, a)8) nunca infringen.
* Sub-letras enumeradas (a)2.a-d, a)5.a-f) se agrupan en la norma general correspondiente;
  se indica en comentarios.
-/

namespace ET.A64
open LexBOE

/-- Hechos de una situación de información y consulta. -/
structure Caso where
  -- a1
  cuestionAfecta : Bool := false        -- hay cuestión que puede afectar a los trabajadores
  informadoYConsultado : Bool := true   -- el empresario informó y consultó
  procedimientoActivo : Bool := false   -- hay procedimiento de información/consulta en curso
  cooperacion : Bool := true            -- se actuó con espíritu de cooperación
  -- a2
  trimestre : Bool := false             -- ha transcurrido el trimestre
  informadoTrimestre : Bool := true     -- recibió la información trimestral
  -- a3
  informacionIgualdad : Bool := true    -- recibió la información anual de igualdad
  incluyeRegistro : Bool := true
  incluyeDatos : Bool := true
  planIgualdad : Bool := false
  incluyePlan : Bool := true
  -- a4
  conoceBalance : Bool := true
  conoceModelos : Bool := true
  informadoSanciones : Bool := true
  informadoAlgoritmos : Bool := true
  informadoAlertas : Bool := true
  contratoCelebrado : Bool := false
  recibeCopias : Bool := true
  diasCopia : Nat := 0                  -- días desde el hecho; ≤ 10 para estar en plazo
  -- a5
  informadoEmpleo : Bool := true
  decisionEmpresa : Bool := false
  informadoDecisiones : Bool := true
  decisionAdoptada : Bool := false
  informePrevio : Bool := true
  -- a6
  informacionFacilitada : Bool := false
  informacionApropiada : Bool := true
  consultaRealizada : Bool := false
  consultaApropiada : Bool := true
  respuestaJustificadaOk : Bool := true
  otraCosaEstablecida : Bool := false   -- «salvo que expresamente esté establecida otra cosa»
  criterioConocido : Bool := true
  informeEmitido : Bool := false
  diasInforme : Nat := 0                -- días desde solicitud; ≤ 15 para estar en plazo
  -- a7
  vigilaNormas : Bool := true
  vigilaSeguridad : Bool := true
  vigilaIgualdad : Bool := true
  obrasSociales : Bool := false
  participaObras : Bool := true
  pactadoProductividad : Bool := false
  colaboraProductividad : Bool := true
  colaboraConciliacion : Bool := true
  informaRepresentados : Bool := true
  -- a9
  convenioEspecifico : Bool := false
  convenioRespetoLegal : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.1 «aquellas cuestiones que puedan afectar a los trabajadores»: ¿la cuestión
  afecta a los trabajadores? -/
  afectaTrabajadores : Bool
  /-- a1.3 «incluyendo, en su caso, la emisión de informe previo»: ¿procede el informe? -/
  informePrevioProcede : Bool
  /-- a1.4 «actuarán con espíritu de cooperación»: ¿es una obligación exigible? -/
  cooperacionExigible : Bool
  /-- a5 «decisiones … que pudieran provocar cambios relevantes»: ¿hay cambios relevantes? -/
  cambiosRelevantes : Bool
  /-- a6 «obtener una respuesta justificada a su eventual informe»: ¿se exige respuesta
  justificada? -/
  respuestaJustificada : Bool
  /-- a7.b «Participar, como se determine por convenio colectivo»: ¿lo regula el convenio? -/
  convenioRegulaParticipacion : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
    [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "tendrá derecho a ser informado y consultado por el empresario",
    supuesto := fun s => s.cuestionAfecta && L.afectaTrabajadores,
    conducta := fun s => s.informadoYConsultado },
  { id := "1.n2", modalidad := .definicion,
    texto := "Se entiende por información la transmisión de datos por el empresario al comité de empresa",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "1.n3", modalidad := .definicion,
    texto := "Por consulta se entiende el intercambio de opiniones y la apertura de un diálogo entre el empresario y el comité de empresa sobre una cuestión determinada",
    supuesto := fun _ => true, conducta := fun _ => L.informePrevioProcede },
  { id := "1.n4", modalidad := .obligacion, destinatario := "el empresario y el comité de empresa",
    texto := "el empresario y el comité de empresa actuarán con espíritu de cooperación",
    supuesto := fun s => s.procedimientoActivo && L.cooperacionExigible,
    conducta := fun s => s.cooperacion },
  -- a2 (a-d se agrupan: derecho a la información trimestral)
  { id := "2.n1", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "El comité de empresa tendrá derecho a ser informado trimestralmente",
    supuesto := fun s => s.trimestre, conducta := fun s => s.informadoTrimestre },
  -- a3
  { id := "3.n1", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "También tendrá derecho a recibir información, al menos anualmente, relativa a la aplicación en la empresa del derecho de igualdad de trato y de oportunidades entre mujeres y hombres",
    supuesto := fun _ => true, conducta := fun s => s.informacionIgualdad },
  -- ref: ET art. 28.2
  { id := "3.n2", modalidad := .obligacion, destinatario := "el empresario",
    texto := "en la que deberá incluirse el registro previsto en el artículo 28.2",
    supuesto := fun s => s.informacionIgualdad, conducta := fun s => s.incluyeRegistro },
  { id := "3.n3", modalidad := .obligacion, destinatario := "el empresario",
    texto := "los datos sobre la proporción de mujeres y hombres en los diferentes niveles profesionales",
    supuesto := fun s => s.informacionIgualdad, conducta := fun s => s.incluyeDatos },
  { id := "3.n4", modalidad := .obligacion, destinatario := "el empresario",
    texto := "de haberse establecido un plan de igualdad, sobre la aplicación del mismo",
    supuesto := fun s => s.planIgualdad, conducta := fun s => s.incluyePlan },
  -- a4
  { id := "4.n1", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "Conocer el balance, la cuenta de resultados, la memoria",
    supuesto := fun _ => true, conducta := fun s => s.conoceBalance },
  { id := "4.n2", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "Conocer los modelos de contrato de trabajo escrito que se utilicen en la empresa",
    supuesto := fun _ => true, conducta := fun s => s.conoceModelos },
  { id := "4.n3", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "Ser informado de todas las sanciones impuestas por faltas muy graves",
    supuesto := fun _ => true, conducta := fun s => s.informadoSanciones },
  { id := "4.n4", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "Ser informado por la empresa de los parámetros, reglas e instrucciones en los que se basan los algoritmos o sistemas de inteligencia artificial",
    supuesto := fun _ => true, conducta := fun s => s.informadoAlgoritmos },
  -- ref: Ley de Prevención de Riesgos Laborales
  { id := "4.n5", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "Ser informado por la empresa de las medidas de actuación previstas con motivo de la activación de alertas por catástrofes y otros fenómenos meteorológicos adversos",
    supuesto := fun _ => true, conducta := fun s => s.informadoAlertas },
  { id := "4.n6", modalidad := .derecho, destinatario := "el comité de empresa",
    texto := "el comité de empresa tendrá derecho a recibir la copia básica de los contratos así como la notificación de las prórrogas y de las denuncias correspondientes a los mismos en el plazo de diez días siguientes a que tuvieran lugar",
    supuesto := fun s => s.contratoCelebrado,
    conducta := fun s => s.recibeCopias && s.diasCopia ≤ 10 },
  -- a5 (a-f se agrupan: derecho a informe previo sobre las cuestiones listadas)
  { id := "5.n1", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "El comité de empresa tendrá derecho a ser informado y consultado sobre la situación y estructura del empleo en la empresa o en el centro de trabajo",
    supuesto := fun _ => true, conducta := fun s => s.informadoEmpleo },
  { id := "5.n2", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "tendrá derecho a ser informado y consultado sobre todas las decisiones de la empresa que pudieran provocar cambios relevantes en cuanto a la organización del trabajo y a los contratos de trabajo en la empresa",
    supuesto := fun s => s.decisionEmpresa && L.cambiosRelevantes,
    conducta := fun s => s.informadoDecisiones },
  { id := "5.n3", modalidad := .derecho, destinatario := "El comité de empresa",
    texto := "El comité de empresa tendrá derecho a emitir informe, con carácter previo a la ejecución por parte del empresario de las decisiones adoptadas por este",
    supuesto := fun s => s.decisionAdoptada, conducta := fun s => s.informePrevio },
  -- a6
  { id := "6.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "La información se deberá facilitar por el empresario al comité de empresa",
    supuesto := fun s => s.informacionFacilitada, conducta := fun s => s.informacionApropiada },
  { id := "6.n2", modalidad := .obligacion, destinatario := "el empresario",
    texto := "en un momento y con un contenido apropiados, en el nivel de dirección y representación correspondiente de la empresa",
    supuesto := fun s => s.consultaRealizada,
    conducta := fun s => s.consultaApropiada && (!L.respuestaJustificada || s.respuestaJustificadaOk) },
  { id := "6.n3", modalidad := .permiso, excepcionDe := ["6.n2"],
    texto := "salvo que expresamente esté establecida otra cosa",
    supuesto := fun s => s.otraCosaEstablecida, conducta := fun _ => true },
  { id := "6.n4", modalidad := .obligacion, destinatario := "el empresario",
    texto := "la consulta deberá permitir que el criterio del comité pueda ser conocido por el empresario",
    supuesto := fun s => s.consultaRealizada, conducta := fun s => s.criterioConocido },
  { id := "6.n5", modalidad := .obligacion, destinatario := "el comité de empresa",
    texto := "Los informes que deba emitir el comité de empresa tendrán que elaborarse en el plazo máximo de quince días desde que hayan sido solicitados y remitidas las informaciones correspondientes",
    supuesto := fun s => s.informeEmitido, conducta := fun s => s.diasInforme ≤ 15 },
  -- a7 (a.1º-a.3º son 7.n1-7.n3)
  { id := "7.n1", modalidad := .obligacion, destinatario := "El comité de empresa",
    texto := "De vigilancia en el cumplimiento de las normas vigentes en materia laboral, de seguridad social y de empleo",
    supuesto := fun _ => true, conducta := fun s => s.vigilaNormas },
  -- ref: ET art. 19
  { id := "7.n2", modalidad := .obligacion, destinatario := "El comité de empresa",
    texto := "De vigilancia y control de las condiciones de seguridad y salud en el desarrollo del trabajo en la empresa",
    supuesto := fun _ => true, conducta := fun s => s.vigilaSeguridad },
  { id := "7.n3", modalidad := .obligacion, destinatario := "El comité de empresa",
    texto := "De vigilancia del respeto y aplicación del principio de igualdad de trato y de oportunidades entre mujeres y hombres",
    supuesto := fun _ => true, conducta := fun s => s.vigilaIgualdad },
  { id := "7.n4", modalidad := .obligacion, destinatario := "El comité de empresa",
    texto := "Participar, como se determine por convenio colectivo, en la gestión de obras sociales establecidas en la empresa en beneficio de los trabajadores o de sus familiares",
    supuesto := fun s => s.obrasSociales && L.convenioRegulaParticipacion,
    conducta := fun s => s.participaObras },
  { id := "7.n5", modalidad := .obligacion, destinatario := "El comité de empresa",
    texto := "Colaborar con la dirección de la empresa para conseguir el establecimiento de cuantas medidas procuren el mantenimiento y el incremento de la productividad",
    supuesto := fun s => s.pactadoProductividad, conducta := fun s => s.colaboraProductividad },
  { id := "7.n6", modalidad := .obligacion, destinatario := "El comité de empresa",
    texto := "Colaborar con la dirección de la empresa en el establecimiento y puesta en marcha de medidas de conciliación",
    supuesto := fun _ => true, conducta := fun s => s.colaboraConciliacion },
  { id := "7.n7", modalidad := .obligacion, destinatario := "El comité de empresa",
    texto := "Informar a sus representados en todos los temas y cuestiones señalados en este artículo",
    supuesto := fun _ => true, conducta := fun s => s.informaRepresentados },
  -- a8: cláusula general «sin perjuicio», no excepciona una norma concreta
  { id := "8.n1", modalidad := .definicion,
    texto := "se entenderá sin perjuicio de las disposiciones específicas previstas en otros artículos de esta ley o en otras normas legales o reglamentarias",
    supuesto := fun _ => true, conducta := fun _ => true },
  -- a9
  { id := "9.n1", modalidad := .permiso, destinatario := "los convenios colectivos",
    texto := "en los convenios colectivos se podrán establecer disposiciones específicas relativas al contenido y a las modalidades de ejercicio de los derechos de información y consulta previstos en este artículo",
    supuesto := fun s => s.convenioRespetoLegal, conducta := fun s => s.convenioEspecifico }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

-- a1
example : veredictoConforme {} = .robusto := by decide +kernel
example : veredictoConforme { cuestionAfecta := true, informadoYConsultado := false }
    = .interpretativo := by decide +kernel
example : veredictoConforme { procedimientoActivo := true, cooperacion := false }
    = .interpretativo := by decide +kernel

-- a2
example : veredictoConforme { trimestre := true, informadoTrimestre := false }
    = .contradictorio := by decide +kernel
example : veredictoConforme { trimestre := true, informadoTrimestre := true }
    = .robusto := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a3
example : veredictoConforme { informacionIgualdad := false } = .contradictorio := by decide +kernel
example : veredictoConforme { informacionIgualdad := true, incluyeRegistro := false }
    = .contradictorio := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a4
example : veredictoConforme { conoceBalance := false } = .contradictorio := by decide +kernel
example : veredictoConforme { contratoCelebrado := true, recibeCopias := false }
    = .contradictorio := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a5
example : veredictoConforme { informadoEmpleo := false } = .contradictorio := by decide +kernel
example : veredictoConforme { decisionEmpresa := true, informadoDecisiones := false }
    = .interpretativo := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a6
example : veredictoConforme { informacionFacilitada := true, informacionApropiada := false }
    = .contradictorio := by decide +kernel
example : veredictoConforme
    { consultaRealizada := true, consultaApropiada := true, respuestaJustificadaOk := false }
    = .interpretativo := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a7
example : veredictoConforme { vigilaNormas := false } = .contradictorio := by decide +kernel
example : veredictoConforme { obrasSociales := true, participaObras := false }
    = .interpretativo := by decide +kernel
example : veredictoConforme {} = .robusto := by decide +kernel

-- a8 (definición: nunca infringe)
example : veredictoConforme {} = .robusto := by decide +kernel
example : veredictoConforme { trimestre := true, informadoTrimestre := true }
    = .robusto := by decide +kernel
example : veredictoConforme { informacionIgualdad := true, incluyeRegistro := true, incluyeDatos := true }
    = .robusto := by decide +kernel

-- a9 (permiso: nunca infringe)
example : veredictoConforme {} = .robusto := by decide +kernel
example : veredictoConforme { convenioEspecifico := true } = .robusto := by decide +kernel
example : veredictoConforme { convenioEspecifico := true, convenioRespetoLegal := false }
    = .robusto := by decide +kernel

end ET.A64
