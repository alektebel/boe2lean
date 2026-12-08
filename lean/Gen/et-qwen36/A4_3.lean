import LexBOE
/-!
# ET art. 48 bis — Permiso parental

Modelado:
* Duraciones en días/semanas; el «año» del acogimiento no se descompone (se usa un Bool).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las referencias a convenios colectivos y al reglamento no se formalizan (regla 6).
-/

namespace ET.A4_3
open LexBOE

/-- Hechos de una situación de permiso parental. -/
structure Caso where
  hijo : Bool := false
  menorAcogido : Bool := false
  acogidoSuperUnAnio : Bool := false
  edadMenor : Nat := 0            -- años
  permisoConcedido : Bool := false
  duracionSemanas : Nat := 0
  jornadaParcial : Bool := false
  derechoGenerado : Bool := false
  ejercicioTransferido : Bool := false
  fechasEspecificadas : Bool := false
  antelacionDias : Nat := 0
  antelacionConvenio : Nat := 10  -- -- ref: convenio colectivo
  fuerzaMayor : Bool := false
  respetaNecesidades : Bool := true
  dosTrabajadoresMismoSujeto : Bool := false
  aplazamiento : Bool := false
  justificadoPorEscrito : Bool := false
  ofertaAlternativa : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a48bis.1 «conforme a lo establecido reglamentariamente»: ¿el régimen de jornada
  parcial se ajusta al reglamento? -/
  parcialConformeReglamento : Bool
  /-- a48bis.2 «teniendo en cuenta la situación de aquella y las necesidades organizativas
  de la empresa»: ¿ese criterio condiciona la comunicación? -/
  respetaNecesidadesOrganizativas : Bool
  /-- a48bis.2 «otros supuestos definidos por los convenios colectivos»: ¿el convenio
  define un supuesto adicional? -/
  convenioDefineOtroSupuesto : Bool
  /-- a48bis.2 «altere seriamente el correcto funcionamiento de la empresa»: ¿se altera
  seriamente? -/
  alteraSeriamenteFuncionamiento : Bool
  /-- a48bis.2 «por un período razonable»: ¿el período de aplazamiento es razonable? -/
  aplazamientoRazonable : Bool
  /-- a48bis.2 «una alternativa de disfrute igual de flexible»: ¿la alternativa lo es? -/
  alternativaIgualFlexible : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .derecho, destinatario := "Las personas trabajadoras",
    texto := "tendrán derecho a un permiso parental",
    supuesto := fun s => (s.hijo || (s.menorAcogido && s.acogidoSuperUnAnio)) && s.edadMenor < 8,
    conducta := fun s => s.permisoConcedido },
  { id := "1.n2", modalidad := .definicion,
    texto := "tendrá una duración no superior a ocho semanas",
    supuesto := fun s => s.permisoConcedido,
    conducta := fun s => s.duracionSemanas ≤ 8 },
  { id := "1.n3", modalidad := .permiso, destinatario := "las personas trabajadoras",
    texto := "podrá disfrutarse a tiempo completo, o en régimen de jornada a tiempo parcial conforme a lo establecido reglamentariamente",
    supuesto := fun s => s.permisoConcedido,
    conducta := fun s => !s.jornadaParcial || L.parcialConformeReglamento },
  { id := "2.n1", modalidad := .definicion,
    texto := "Este permiso constituye un derecho individual de las personas trabajadoras, hombres o mujeres",
    supuesto := fun s => s.derechoGenerado, conducta := fun _ => true },
  { id := "2.n2", modalidad := .prohibicion,
    texto := "sin que pueda transferirse su ejercicio",
    supuesto := fun s => s.derechoGenerado, conducta := fun s => s.ejercicioTransferido },
  { id := "2.n3", modalidad := .obligacion, destinatario := "la persona trabajadora",
    texto := "Corresponderá a la persona trabajadora especificar la fecha de inicio y fin del disfrute",
    supuesto := fun s => s.derechoGenerado, conducta := fun s => s.fechasEspecificadas },
  { id := "2.n4", modalidad := .obligacion, destinatario := "la persona trabajadora",
    texto := "debiendo comunicarlo a la empresa con una antelación de diez días o la concretada por los convenios colectivos, salvo fuerza mayor",
    supuesto := fun s => s.fechasEspecificadas,
    conducta := fun s => (s.fuerzaMayor || s.antelacionDias ≥ s.antelacionConvenio)
      && (!L.respetaNecesidadesOrganizativas || s.respetaNecesidades) },
  { id := "2.n5", modalidad := .obligacion, destinatario := "la empresa",
    texto := "justificándolo por escrito y después de haber ofrecido una alternativa de disfrute igual de flexible",
    supuesto := fun s => s.aplazamiento,
    conducta := fun s => s.justificadoPorEscrito && (!L.alternativaIgualFlexible || s.ofertaAlternativa) },
  { id := "2.n6", modalidad := .permiso, destinatario := "la empresa",
    texto := "ésta podrá aplazar la concesión del permiso por un período razonable",
    supuesto := fun s => s.dosTrabajadoresMismoSujeto
      || (L.convenioDefineOtroSupuesto && L.alteraSeriamenteFuncionamiento),
    conducta := fun s => s.aplazamiento && L.aplazamientoRazonable }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- Hijo de 3 años, permiso no concedido: el derecho (1.n1) se infringe en toda lectura. -/
example : veredictoConforme { hijo := true, edadMenor := 3, permisoConcedido := false }
  = .contradictorio := by decide +kernel

/-- Hijo de 3 años, permiso concedido: conforme en toda lectura. -/
example : veredictoConforme { hijo := true, edadMenor := 3, permisoConcedido := true }
  = .robusto := by decide +kernel

/-- Menor acogido por tiempo no superior a un año: el supuesto de 1.n1 no se cumple. -/
example : veredictoConforme
    { menorAcogido := true, acogidoSuperUnAnio := false, edadMenor := 2, permisoConcedido := false }
    = .robusto := by decide +kernel

/-- Derecho generado y ejercicio transferido: se infringe la prohibición (2.n2). -/
example : veredictoConforme
    { derechoGenerado := true, ejercicioTransferido := true, fechasEspecificadas := true,
      antelacionDias := 10, respetaNecesidades := true }
    = .contradictorio := by decide +kernel

/-- Cumplimiento correcto: conforme en toda lectura. -/
example : veredictoConforme
    { derechoGenerado := true, fechasEspecificadas := true, antelacionDias := 10,
      respetaNecesidades := true }
    = .robusto := by decide +kernel

/-- Comunicación sin tener en cuenta las necesidades organizativas: el incumplimiento de
2.n4 depende de la lectura de «teniendo en cuenta…». -/
example : veredictoConforme
    { derechoGenerado := true, fechasEspecificadas := true, antelacionDias := 10,
      respetaNecesidades := false }
    = .interpretativo := by decide +kernel

/-- Aplazamiento sin justificación por escrito: se infringe 2.n5 en toda lectura. -/
example : veredictoConforme
    { derechoGenerado := true, fechasEspecificadas := true, antelacionDias := 10,
      respetaNecesidades := true, aplazamiento := true, justificadoPorEscrito := false }
    = .contradictorio := by decide +kernel

end ET.A4_3
