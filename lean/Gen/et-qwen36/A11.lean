import LexBOE
/-!
# ET art. 11 — Contrato formativo

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 365 días (aproximación del formalizador).
* Dinero en céntimos.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Varias frases reglamentarias, definicionales o de remisión a otro ordenamiento se omiten
  (véanse los comentarios `-- NO FORMALIZADO:`).
-/

namespace ET.A11
open LexBOE

def mes : Nat := 30
def anio : Nat := 365

/-- Hechos de una situación de contrato formativo. -/
structure Caso where
  alternancia : Bool := false            -- contrato de formación en alternancia (ap. 2)
  practica : Bool := false               -- contrato para la obtención de práctica profesional (ap. 3)
  edad : Nat := 25
  discapacidad : Bool := false
  exclusionSocial : Bool := false
  empresaInsercion : Bool := false       -- cualificada y activa en el registro (4.d)
  certificadosNivel12 : Bool := false    -- 2.b
  duracion : Nat := 0                    -- días
  anyosDesdeEstudios : Nat := 0          -- años, 3.b
  experienciaPrevia : Nat := 0           -- días, 2.j
  experienciaPreviaPracticas : Nat := 0  -- días, 3.b
  anyoContrato : Nat := 1                -- 1.º o 2.º año (2.i, 2.m)
  tiempoEfectivoPct : Nat := 0           -- % de la jornada máxima, 2.i
  previsionConvencional : Bool := false  -- el convenio fija retribución para estos contratos (2.m)
  retribucionConvenioGrupo : Nat := 0    -- céntimos, grupo profesional de convenio
  retribucion : Nat := 0                 -- céntimos
  smiProporcion : Nat := 0               -- SMI en proporción al tiempo efectivo
  retribucionMinimaAlternancia : Nat := 0
  periodoPrueba : Bool := false
  duracionPrueba : Nat := 0
  horasExtraordinarias : Bool := false
  horasComplementarias : Bool := false
  nocturnoOTurnos : Bool := false
  supuesto353 : Bool := false            -- «supuesto previsto en el artículo 35.3»
  contratoEscrito : Bool := true
  planFormativoIncluido : Bool := false
  acuerdosIncluidos : Bool := false
  tutoresDesignados : Bool := false
  seguimientoPlan : Bool := true
  coordinacionCentro : Bool := true
  planElaborado : Bool := false
  contratoPrevioMismoCiclo : Bool := false
  distintasActividades : Bool := false
  tiempoAcumuladoMismaTitulacion : Nat := 0
  tiempoMismoPuesto : Nat := 0
  finalizacion : Bool := false
  certificacionPractica : Bool := false
  interrupcion : Bool := false
  continuacionEnEmpresa : Bool := false
  nuevoPeriodoPrueba : Bool := false
  incumplimientoFormativas : Bool := false
  informacionRLT : Bool := false
  contratosUnicos : Bool := false
  informacionRLTUnicos : Bool := false
  negociacionColectiva : Bool := false
  criteriosFijados : Bool := false
  solicitudInformacion : Bool := false
  trasladoInformacion : Bool := false
  valorLiberatorio : Bool := false
  flexibilidadInterna : Bool := false
  sustituyeFunciones : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- 2.c «deberá estar directamente relacionada con las actividades formativas». -/
  actividadDirectamenteRelacionada : Bool
  /-- 2.d y 3.f «la formación o experiencia adecuadas». -/
  tutorAdecuado : Bool
  /-- 3.e «salvo lo dispuesto en convenio colectivo». -/
  convenioPrueba : Bool
  /-- 3.f «la práctica profesional adecuada al nivel de estudios». -/
  practicaAdecuada : Bool
  /-- 4.h «celebrados en fraude de ley». -/
  fraudeDeLey : Bool
  /-- 2.k «debido a la naturaleza de la actividad». -/
  naturalezaActividad : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a =>
    [true, false].flatMap fun b =>
      [true, false].flatMap fun c =>
        [true, false].flatMap fun d =>
          [true, false].flatMap fun e =>
            [true, false].map fun f => ⟨a, b, c, d, e, f⟩

/-- Base convencional proporcional al tiempo de trabajo efectivo (2.m). -/
def baseConv (s : Caso) : Nat := proporcional s.retribucionConvenioGrupo s.tiempoEfectivoPct 100

/-- Piso retributivo del contrato de formación en alternancia en defecto de convenio (2.m). -/
def pisoAlternancia (s : Caso) : Nat :=
  proporcional (baseConv s) (if s.anyoContrato == 1 then 60 else 75) 100

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .definicion,
    texto := "El contrato formativo tendrá por objeto la formación en alternancia",
    supuesto := fun s => s.alternancia || s.practica, conducta := fun _ => true },
  -- apartado 2
  { id := "2.n1", modalidad := .prohibicion,
    texto := "el contrato solo podrá ser concertado con personas de hasta treinta años",
    supuesto := fun s => s.alternancia && s.certificadosNivel12,
    conducta := fun s => s.edad > 30 },
  { id := "2.n2", modalidad := .obligacion,
    texto := "deberá estar directamente relacionada con las actividades formativas que justifican la contratación laboral",
    supuesto := fun s => s.alternancia,
    conducta := fun _ => L.actividadDirectamenteRelacionada },
  { id := "2.n3", modalidad := .obligacion,
    texto := "contará con una persona tutora designada por el centro o entidad de formación y otra designada por la empresa",
    supuesto := fun s => s.alternancia, conducta := fun s => s.tutoresDesignados },
  { id := "2.n4", modalidad := .obligacion,
    texto := "deberá contar con la formación o experiencia adecuadas para tales tareas",
    supuesto := fun s => s.alternancia, conducta := fun _ => L.tutorAdecuado },
  { id := "2.n5", modalidad := .obligacion,
    texto := "tendrá como función dar seguimiento al plan formativo individual en la empresa",
    supuesto := fun s => s.alternancia, conducta := fun s => s.seguimientoPlan },
  { id := "2.n6", modalidad := .obligacion,
    texto := "deberá, a su vez, garantizar la coordinación con la persona tutora en la empresa",
    supuesto := fun s => s.alternancia, conducta := fun s => s.coordinacionCentro },
  { id := "2.n7", modalidad := .prohibicion,
    texto := "con un mínimo de tres meses",
    supuesto := fun s => s.alternancia, conducta := fun s => s.duracion < 3 * mes },
  { id := "2.n8", modalidad := .prohibicion,
    texto := "un máximo de dos años",
    supuesto := fun s => s.alternancia, conducta := fun s => s.duracion > 2 * anio },
  { id := "2.n9", modalidad := .prohibicion,
    texto := "Solo podrá celebrarse un contrato de formación en alternancia por cada ciclo formativo",
    supuesto := fun s => s.alternancia, conducta := fun s => s.contratoPrevioMismoCiclo },
  { id := "2.n10", modalidad := .permiso, excepcionDe := ["2.n9"],
    texto := "podrán formalizarse contratos de formación en alternancia con varias empresas en base al mismo ciclo",
    supuesto := fun s => s.alternancia && s.distintasActividades, conducta := fun _ => true },
  { id := "2.n11", modalidad := .prohibicion,
    texto := "no podrá ser superior al 65 por ciento, durante el primer año, o al 85 por ciento, durante el segundo",
    supuesto := fun s => s.alternancia,
    conducta := fun s => if s.anyoContrato == 1 then s.tiempoEfectivoPct > 65 else s.tiempoEfectivoPct > 85 },
  { id := "2.n12", modalidad := .prohibicion,
    texto := "No se podrán celebrar contratos formativos en alternancia cuando la actividad o puesto de trabajo correspondiente al contrato haya sido desempeñado con anterioridad",
    supuesto := fun s => s.alternancia, conducta := fun s => s.experienciaPrevia > 6 * mes },
  { id := "2.n13", modalidad := .prohibicion,
    texto := "no podrán realizar horas complementarias ni horas extraordinarias",
    supuesto := fun s => s.alternancia,
    conducta := fun s => s.horasComplementarias || s.horasExtraordinarias },
  -- ref: ET art. 35.3
  { id := "2.n14", modalidad := .permiso, excepcionDe := ["2.n13"],
    texto := "salvo en el supuesto previsto en el artículo 35.3",
    supuesto := fun s => s.alternancia && s.supuesto353, conducta := fun _ => true },
  { id := "2.n15", modalidad := .prohibicion,
    texto := "Tampoco podrán realizar trabajos nocturnos ni trabajo a turnos",
    supuesto := fun s => s.alternancia, conducta := fun s => s.nocturnoOTurnos },
  { id := "2.n16", modalidad := .permiso, excepcionDe := ["2.n15"],
    texto := "Excepcionalmente, podrán realizarse actividades laborales en los citados periodos",
    supuesto := fun s => s.alternancia && L.naturalezaActividad, conducta := fun _ => true },
  { id := "2.n17", modalidad := .prohibicion,
    texto := "No podrá establecerse periodo de prueba en estos contratos",
    supuesto := fun s => s.alternancia, conducta := fun s => s.periodoPrueba },
  { id := "2.n18", modalidad := .prohibicion,
    texto := "la retribución no podrá ser inferior al sesenta por ciento el primer año ni al setenta y cinco por ciento el segundo",
    supuesto := fun s => s.alternancia && !s.previsionConvencional,
    conducta := fun s => s.retribucion < pisoAlternancia s },
  { id := "2.n19", modalidad := .prohibicion,
    texto := "En ningún caso la retribución podrá ser inferior al salario mínimo interprofesional en proporción al tiempo de trabajo efectivo",
    supuesto := fun s => s.alternancia, conducta := fun s => s.retribucion < s.smiProporcion },
  -- apartado 3
  { id := "3.n1", modalidad := .permiso,
    texto := "Podrá concertarse con quienes estuviesen en posesión de un título universitario",
    supuesto := fun s => s.practica, conducta := fun _ => true },
  { id := "3.n2", modalidad := .obligacion,
    texto := "deberá concertarse dentro de los tres años, o de los cinco años si se concierta con una persona con discapacidad",
    supuesto := fun s => s.practica,
    conducta := fun s => s.anyosDesdeEstudios ≤ (if s.discapacidad then 5 else 3) },
  { id := "3.n3", modalidad := .prohibicion,
    texto := "No podrá suscribirse con quien ya haya obtenido experiencia profesional o realizado actividad formativa en la misma actividad dentro de la empresa por un tiempo superior a tres meses",
    supuesto := fun s => s.practica, conducta := fun s => s.experienciaPreviaPracticas > 3 * mes },
  { id := "3.n4", modalidad := .prohibicion,
    texto := "La duración de este contrato no podrá ser inferior a seis meses",
    supuesto := fun s => s.practica, conducta := fun s => s.duracion < 6 * mes },
  { id := "3.n5", modalidad := .prohibicion,
    texto := "ni exceder de un año",
    supuesto := fun s => s.practica, conducta := fun s => s.duracion > anio },
  -- NO FORMALIZADO: 3.c, párrafo 2.º, remisión a la duración que fijen los convenios
  -- colectivos «atendiendo a las características del sector» (término abierto y de remisión).
  { id := "3.n6", modalidad := .prohibicion,
    texto := "Ninguna persona podrá ser contratada en la misma o distinta empresa por tiempo superior a los máximos previstos en el apartado anterior",
    supuesto := fun s => s.practica,
    conducta := fun s => s.tiempoAcumuladoMismaTitulacion > anio },
  { id := "3.n7", modalidad := .prohibicion,
    texto := "Tampoco se podrá estar contratado en formación en la misma empresa para el mismo puesto de trabajo por tiempo superior a los máximos previstos",
    supuesto := fun s => s.practica, conducta := fun s => s.tiempoMismoPuesto > anio },
  { id := "3.n8", modalidad := .prohibicion,
    texto := "podrá exceder de un mes",
    supuesto := fun s => s.practica && s.periodoPrueba, conducta := fun s => s.duracionPrueba > mes },
  { id := "3.n9", modalidad := .permiso, excepcionDe := ["3.n8"],
    texto := "salvo lo dispuesto en convenio colectivo",
    supuesto := fun s => s.practica && L.convenioPrueba, conducta := fun _ => true },
  { id := "3.n10", modalidad := .obligacion,
    texto := "El puesto de trabajo deberá permitir la obtención de la práctica profesional adecuada al nivel de estudios o de formación objeto del contrato",
    supuesto := fun s => s.practica, conducta := fun _ => L.practicaAdecuada },
  { id := "3.n11", modalidad := .obligacion,
    texto := "La empresa elaborará el plan formativo individual en el que se especifique el contenido de la práctica profesional",
    supuesto := fun s => s.practica, conducta := fun s => s.planElaborado },
  { id := "3.n12", modalidad := .obligacion,
    texto := "asignará tutor o tutora que cuente con la formación o experiencia adecuadas para el seguimiento del plan y el correcto cumplimiento del objeto del contrato",
    supuesto := fun s => s.practica, conducta := fun _ => L.tutorAdecuado },
  { id := "3.n13", modalidad := .derecho,
    texto := "la persona trabajadora tendrá derecho a la certificación del contenido de la práctica realizada",
    supuesto := fun s => s.practica && s.finalizacion, conducta := fun s => s.certificacionPractica },
  { id := "3.n14", modalidad := .prohibicion,
    texto := "no podrán realizar horas extraordinarias",
    supuesto := fun s => s.practica, conducta := fun s => s.horasExtraordinarias },
  -- ref: ET art. 35.3
  { id := "3.n15", modalidad := .permiso, excepcionDe := ["3.n14"],
    texto := "salvo en el supuesto previsto en el artículo 35.3",
    supuesto := fun s => s.practica && s.supuesto353, conducta := fun _ => true },
  { id := "3.n16", modalidad := .prohibicion,
    texto := "la retribución podrá ser inferior a la retribución mínima establecida",
    supuesto := fun s => s.practica,
    conducta := fun s => s.retribucion < s.retribucionMinimaAlternancia || s.retribucion < s.smiProporcion },
  -- apartado 4
  { id := "4.n1", modalidad := .efecto,
    texto := "La acción protectora de la Seguridad Social de las personas que suscriban un contrato formativo comprenderá todas las contingencias protegibles y prestaciones",
    supuesto := fun s => s.alternancia || s.practica, conducta := fun _ => true },
  { id := "4.n2", modalidad := .efecto,
    texto := "interrumpirán el cómputo de la duración del contrato",
    supuesto := fun s => s.interrupcion, conducta := fun _ => true },
  { id := "4.n3", modalidad := .obligacion,
    texto := "deberá formalizarse por escrito",
    supuesto := fun s => s.alternancia || s.practica, conducta := fun s => s.contratoEscrito },
  { id := "4.n4", modalidad := .obligacion,
    texto := "incluirá obligatoriamente el texto del plan formativo individual",
    supuesto := fun s => s.alternancia || s.practica, conducta := fun s => s.planFormativoIncluido },
  { id := "4.n5", modalidad := .obligacion,
    texto := "Igualmente, incorporará el texto de los acuerdos y convenios",
    supuesto := fun s => s.alternancia || s.practica, conducta := fun s => s.acuerdosIncluidos },
  { id := "4.n6", modalidad := .efecto, excepcionDe := ["2.n1", "2.n8"],
    texto := "Los límites de edad y en la duración máxima del contrato formativo no serán de aplicación",
    supuesto := fun s => (s.discapacidad || s.exclusionSocial) && s.empresaInsercion,
    conducta := fun _ => true },
  { id := "4.n7", modalidad := .permiso,
    texto := "se podrán determinar los puestos de trabajo, actividades, niveles o grupos profesionales que podrán desempeñarse por medio de contrato formativo",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "4.n8", modalidad := .permiso,
    texto := "podrán concertar contratos formativos siempre que las personas contratadas bajo esta modalidad no sustituyan funciones o tareas realizadas habitualmente",
    supuesto := fun s => s.flexibilidadInterna && !s.sustituyeFunciones, conducta := fun _ => true },
  { id := "4.n9", modalidad := .prohibicion,
    texto := "no podrá concertarse un nuevo periodo de prueba",
    supuesto := fun s => s.continuacionEnEmpresa && s.nuevoPeriodoPrueba,
    conducta := fun s => s.nuevoPeriodoPrueba },
  { id := "4.n10", modalidad := .efecto,
    texto := "se entenderán concertados como contratos indefinidos de carácter ordinario",
    supuesto := fun s => L.fraudeDeLey || s.incumplimientoFormativas, conducta := fun _ => true },
  -- apartado 5
  { id := "5.n1", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa pondrá en conocimiento de la representación legal de las personas trabajadoras los acuerdos de cooperación",
    supuesto := fun s => s.alternancia || s.practica, conducta := fun s => s.informacionRLT },
  { id := "5.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa deberá trasladar a la representación legal de las personas trabajadoras toda la información de la que disponga",
    supuesto := fun s => s.contratosUnicos, conducta := fun s => s.informacionRLTUnicos },
  -- apartado 6
  -- NO FORMALIZADO: 6.n1 «una presencia equilibrada» califica el contenido de los criterios a
  -- fijar en negociación, no una condición del caso; no se operacionaliza como Lectura.
  { id := "6.n1", modalidad := .obligacion,
    texto := "se fijarán criterios y procedimientos tendentes a conseguir una presencia equilibrada de hombres y mujeres",
    supuesto := fun s => s.negociacionColectiva, conducta := fun s => s.criteriosFijados },
  { id := "6.n2", modalidad := .permiso,
    texto := "podrán establecerse compromisos de conversión de los contratos formativos en contratos por tiempo indefinido",
    supuesto := fun s => s.negociacionColectiva, conducta := fun _ => true },
  -- apartado 7
  { id := "7.n1", modalidad := .permiso, destinatario := "Las empresas",
    texto := "podrán solicitar por escrito al servicio público de empleo competente, información relativa a si las personas a las que pretenden contratar han estado previamente contratadas",
    supuesto := fun _ => true, conducta := fun s => s.solicitudInformacion },
  { id := "7.n2", modalidad := .obligacion, destinatario := "La empresa",
    texto := "Dicha información deberá ser trasladada a la representación legal de las personas trabajadoras",
    supuesto := fun s => s.solicitudInformacion, conducta := fun s => s.trasladoInformacion },
  { id := "7.n3", modalidad := .efecto,
    texto := "tendrá valor liberatorio a efectos de no exceder la duración máxima de este contrato",
    supuesto := fun s => s.solicitudInformacion, conducta := fun s => s.valorLiberatorio }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- Apartado 1 (sólo definicional: conforme en toda lectura)
example : veredictoConforme { } = .robusto := by decide +kernel
example : veredictoConforme { edad := 40 } = .robusto := by decide +kernel
example : veredictoConforme { duracion := 100 } = .robusto := by decide +kernel

-- Apartado 2
example : veredictoConforme { alternancia := true, certificadosNivel12 := true, edad := 35 }
  = .contradictorio := by decide +kernel
example : veredictoConforme { alternancia := true, periodoPrueba := true }
  = .contradictorio := by decide +kernel
example : veredictoConforme
    { alternancia := true, duracion := 12 * mes, tutoresDesignados := true,
      planFormativoIncluido := true, acuerdosIncluidos := true, informacionRLT := true }
    = .interpretativo := by decide +kernel

-- Apartado 3
example : veredictoConforme { practica := true, duracion := 2 * anio }
  = .contradictorio := by decide +kernel
example : veredictoConforme { practica := true, duracion := 3 * mes }
  = .contradictorio := by decide +kernel
example : veredictoConforme
    { practica := true, duracion := 8 * mes, anyosDesdeEstudios := 1, planElaborado := true,
      planFormativoIncluido := true, acuerdosIncluidos := true, informacionRLT := true }
    = .interpretativo := by decide +kernel

-- Apartado 4
example : veredictoEfecto "4.n6" { discapacidad := true, empresaInsercion := true }
  = .robusto := by decide +kernel
example : veredictoConforme { continuacionEnEmpresa := true, nuevoPeriodoPrueba := true }
  = .contradictorio := by decide +kernel
example : veredictoConforme { } = .robusto := by decide +kernel

-- Apartado 5
example : veredictoConforme { alternancia := true, informacionRLT := false }
  = .contradictorio := by decide +kernel
example : veredictoConforme { contratosUnicos := true, informacionRLTUnicos := false }
  = .contradictorio := by decide +kernel
example : veredictoConforme { } = .robusto := by decide +kernel

-- Apartado 6
example : veredictoConforme { negociacionColectiva := true, criteriosFijados := false }
  = .contradictorio := by decide +kernel
example : veredictoConforme { negociacionColectiva := true, criteriosFijados := true }
  = .robusto := by decide +kernel
example : veredictoConforme { negociacionColectiva := false } = .robusto := by decide +kernel

-- Apartado 7
example : veredictoEfecto "7.n3" { solicitudInformacion := true, valorLiberatorio := true }
  = .robusto := by decide +kernel
example : veredictoConforme { solicitudInformacion := true, trasladoInformacion := false }
  = .contradictorio := by decide +kernel
example : veredictoConforme { solicitudInformacion := true, trasladoInformacion := true }
  = .robusto := by decide +kernel

end ET.A11
