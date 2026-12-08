import LexBOE
/-!
# ET art. 65 — Capacidad y sigilo profesional

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las referencias a la Ley 36/2011 y al RDL 5/2000 se mencionan en comentarios, no se formalizan.
-/

namespace ET.A65
open LexBOE

/-- Hechos de una situación relativa a la capacidad y sigilo del comité de empresa. -/
structure Caso where
  -- a1
  decisionMajoritaria : Bool := true
  ejerceAcciones : Bool := false
  -- a2
  informacionComunicadaReservada : Bool := false
  observaSigilo : Bool := true
  -- a3
  documentoEntregado : Bool := false
  usoFueraAmbito : Bool := false
  usoFinesDistintos : Bool := false
  mandatoExpirado : Bool := false
  observaSigiloPostMandato : Bool := true
  -- a4
  informacionSecreta : Bool := false
  comunicaInformacion : Bool := true
  datosVolumenEmpleo : Bool := false
  -- a5
  impugnacionDecisionEmpresa : Bool := false
  decisionReservaONoComunicacion : Bool := false
  litigiosSigilo : Bool := false
  negativaInformacion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «en todo lo relativo al ámbito de sus competencias»: ¿la acción ejercida es relativa
  al ámbito de competencias del comité? -/
  relativoCompetencias : Bool
  /-- a2 «en legítimo y objetivo interés de la empresa o del centro de trabajo»: ¿la
  comunicación se hizo en legítimo y objetivo interés? -/
  legitimoInteres : Bool
  /-- a4 «según criterios objetivos»: ¿los criterios son objetivos? -/
  criteriosObjetivos : Bool
  /-- a4 «obstaculizar el funcionamiento de la empresa o del centro de trabajo»: ¿la
  divulgación obstaculizaría el funcionamiento? -/
  obstaculizaFuncionamiento : Bool
  /-- a4 «ocasionar graves perjuicios en su estabilidad económica»: ¿la divulgación
  ocasionaría graves perjuicios? -/
  gravesPerjuicios : Bool
  /-- a5 «determinadas informaciones»: ¿se trata de informaciones determinadas? -/
  determinadasInformaciones : Bool
  /-- a5 «negativa injustificada»: ¿la negativa es injustificada? -/
  injustificada : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].flatMap fun f =>
        [true, false].map fun g => ⟨a, b, c, d, e, f, g⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .derecho, destinatario := "al comité de empresa",
    texto := "Se reconoce al comité de empresa capacidad, como órgano colegiado, para ejercer acciones administrativas o judiciales en todo lo relativo al ámbito de sus competencias, por decisión mayoritaria de sus miembros.",
    supuesto := fun s => s.decisionMajoritaria && L.relativoCompetencias,
    conducta := fun s => s.ejerceAcciones },
  -- a2
  { id := "2.n1", modalidad := .obligacion,
    destinatario := "Los miembros del comité de empresa y este en su conjunto, así como, en su caso, los expertos que les asistan",
    texto := "deberán observar el deber de sigilo con respecto a aquella información que, en legítimo y objetivo interés de la empresa o del centro de trabajo, les haya sido expresamente comunicada con carácter reservado.",
    supuesto := fun s => s.informacionComunicadaReservada && L.legitimoInteres,
    conducta := fun s => s.observaSigilo },
  -- a3
  { id := "3.n1", modalidad := .prohibicion, destinatario := "el comité",
    texto := "ningún tipo de documento entregado por la empresa al comité podrá ser utilizado fuera del estricto ámbito de aquella ni para fines distintos de los que motivaron su entrega.",
    supuesto := fun s => s.documentoEntregado,
    conducta := fun s => s.usoFueraAmbito || s.usoFinesDistintos },
  { id := "3.n2", modalidad := .obligacion,
    destinatario := "los miembros del comité de empresa y los expertos",
    texto := "El deber de sigilo subsistirá incluso tras la expiración de su mandato e independientemente del lugar en que se encuentren.",
    supuesto := fun s => s.mandatoExpirado,
    conducta := fun s => s.observaSigiloPostMandato },
  -- a4
  { id := "4.n1", modalidad := .permiso, destinatario := "la empresa",
    texto := "Excepcionalmente, la empresa no estará obligada a comunicar aquellas informaciones específicas relacionadas con secretos industriales, financieros o comerciales cuya divulgación pudiera, según criterios objetivos, obstaculizar el funcionamiento de la empresa o del centro de trabajo u ocasionar graves perjuicios en su estabilidad económica.",
    supuesto := fun s => s.informacionSecreta && L.criteriosObjetivos &&
      (L.obstaculizaFuncionamiento || L.gravesPerjuicios),
    conducta := fun s => !s.comunicaInformacion },
  { id := "4.n2", modalidad := .prohibicion, destinatario := "la empresa",
    texto := "Esta excepción no abarca aquellos datos que tengan relación con el volumen de empleo en la empresa.",
    supuesto := fun s => s.datosVolumenEmpleo,
    conducta := fun s => !s.comunicaInformacion,
    excepcionDe := ["4.n1"] },
  -- a5
  -- ref: Ley 36/2011, art. 123 y ss. (proceso de conflictos colectivos)
  { id := "5.n1", modalidad := .efecto,
    texto := "La impugnación de las decisiones de la empresa de atribuir carácter reservado o de no comunicar determinadas informaciones a los representantes de los trabajadores se tramitará conforme al proceso de conflictos colectivos regulado en el capítulo VIII del título II del libro segundo de la Ley 36/2011, de 10 de octubre, reguladora de la Jurisdicción Social.",
    supuesto := fun s => s.impugnacionDecisionEmpresa && s.decisionReservaONoComunicacion &&
      L.determinadasInformaciones,
    conducta := fun _ => true },
  { id := "5.n2", modalidad := .efecto,
    texto := "Asimismo, se tramitarán conforme a este proceso los litigios relativos al cumplimiento por los representantes de los trabajadores y por los expertos que les asistan de su obligación de sigilo.",
    supuesto := fun s => s.litigiosSigilo,
    conducta := fun _ => true },
  -- ref: RDL 5/2000 (Ley sobre Infracciones y Sanciones en el Orden Social)
  { id := "5.n3", modalidad := .definicion,
    texto := "Lo dispuesto en este apartado se entiende sin perjuicio de lo previsto en el texto refundido de la Ley sobre Infracciones y Sanciones en el Orden Social, aprobado por el Real Decreto Legislativo 5/2000, de 4 de agosto, para los casos de negativa injustificada de la información a que tienen derecho los representantes de los trabajadores.",
    supuesto := fun s => s.negativaInformacion && L.injustificada,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- a1: decisión mayoritaria, sin ejercicio de acciones: la infracción depende de si la
acción es «relativa al ámbito de sus competencias». -/
example : veredictoConforme { decisionMajoritaria := true, ejerceAcciones := false }
    = .interpretativo := by decide +kernel

/-- a1: decisión mayoritaria y acciones ejercidas: conforme en toda lectura. -/
example : veredictoConforme { decisionMajoritaria := true, ejerceAcciones := true }
    = .robusto := by decide +kernel

/-- a1: sin decisión mayoritaria: el derecho no llega a aplicar. -/
example : veredictoConforme { decisionMajoritaria := false } = .robusto := by decide +kernel

/-- a2: información reservada comunicada, sigilo no observado: la infracción depende de si
la comunicación fue «en legítimo y objetivo interés». -/
example : veredictoConforme
    { decisionMajoritaria := false, informacionComunicadaReservada := true, observaSigilo := false }
    = .interpretativo := by decide +kernel

/-- a2: información reservada y sigilo observado: conforme. -/
example : veredictoConforme
    { decisionMajoritaria := false, informacionComunicadaReservada := true, observaSigilo := true }
    = .robusto := by decide +kernel

/-- a2: información no comunicada con carácter reservado: el deber de sigilo no aplica. -/
example : veredictoConforme
    { decisionMajoritaria := false, informacionComunicadaReservada := false }
    = .robusto := by decide +kernel

/-- a3: documento entregado y usado fuera del ámbito: infracción en toda lectura. -/
example : veredictoConforme
    { decisionMajoritaria := false, documentoEntregado := true, usoFueraAmbito := true }
    = .contradictorio := by decide +kernel

/-- a3: documento entregado pero usado correctamente: conforme. -/
example : veredictoConforme
    { decisionMajoritaria := false, documentoEntregado := true, usoFueraAmbito := false,
      usoFinesDistintos := false }
    = .robusto := by decide +kernel

/-- a3: mandato expirado y sigilo no observado: infracción en toda lectura. -/
example : veredictoConforme
    { decisionMajoritaria := false, mandatoExpirado := true, observaSigiloPostMandato := false }
    = .contradictorio := by decide +kernel

/-- a4: datos de volumen de empleo no comunicados: la prohibición de 4.n2 se infringe. -/
example : veredictoConforme
    { decisionMajoritaria := false, datosVolumenEmpleo := true, comunicaInformacion := false }
    = .contradictorio := by decide +kernel

/-- a4: datos de volumen de empleo comunicados: conforme. -/
example : veredictoConforme
    { decisionMajoritaria := false, datosVolumenEmpleo := true, comunicaInformacion := true }
    = .robusto := by decide +kernel

/-- a4: información secreta no comunicada: el permiso de 4.n1 no infringe; conforme. -/
example : veredictoConforme
    { decisionMajoritaria := false, informacionSecreta := true, comunicaInformacion := false }
    = .robusto := by decide +kernel

/-- a5: impugnación de decisión de reserva: el efecto 5.n1 se produce sólo si se trata de
«determinadas informaciones». -/
example : veredictoEfecto "5.n1"
    { decisionMajoritaria := false, impugnacionDecisionEmpresa := true,
      decisionReservaONoComunicacion := true }
    = .interpretativo := by decide +kernel

/-- a5: litigios sobre sigilo: el efecto 5.n2 se produce en toda lectura. -/
example : veredictoEfecto "5.n2"
    { decisionMajoritaria := false, litigiosSigilo := true }
    = .robusto := by decide +kernel

/-- a5: negativa a informar: la definición de 5.n3 no infringe ni produce efecto; conforme. -/
example : veredictoConforme
    { decisionMajoritaria := false, negativaInformacion := true }
    = .robusto := by decide +kernel

end ET.A65
