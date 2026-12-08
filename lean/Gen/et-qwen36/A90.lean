import LexBOE
/-!
# ET art. 90 — Validez (convenios colectivos)

Modelado:
* Plazos en días: quince días para presentar (a90.2), veinte para publicar (a90.3).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* No hay prohibiciones ni excepciones marcadas en el texto; las obligaciones se
  infringuen cuando el supuesto se cumple y la conducta falta.
-/

namespace ET.A90
open LexBOE

/-- Hechos de una situación de convenio colectivo. -/
structure Caso where
  convenioColectivo : Bool := true       -- «los convenios colectivos a que se refiere esta ley»
  formalizadoPorEscrito : Bool := true
  firmado : Bool := false
  diasHastaPresentacion : Nat := 0       -- días desde la firma hasta la presentación
  presentado : Bool := false
  registrado : Bool := false
  remitidoADeposito : Bool := false
  diasHastaPublicacion : Nat := 0        -- días desde la presentación hasta la publicación
  publicado : Bool := false
  vigorEnFechaAcordada : Bool := false
  conculcaLegalidad : Bool := false
  lesionaInteresTerceros : Bool := false
  dirigeAJurisdiccion : Bool := false
  audienciaPartes : Bool := false
  deficienciasCiertas : Bool := false
  resuelveDeficiencias : Bool := false
  contieneDiscriminaciones : Bool := false
  velaIgualdad : Bool := false
  recabaAsesoramiento : Bool := false
  pusoEnConocimiento : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a90.5 «lesiona gravemente el interés de terceros»: ¿la lesión es grave? -/
  lesionaGravemente : Bool
  /-- a90.5 «resolverá sobre las posibles deficiencias»: ¿bastan deficiencias posibles? -/
  deficienciasPosiblesBastan : Bool
  /-- a90.6 «los convenios colectivos que pudieran contener discriminaciones»: ¿basta la
  mera posibilidad de discriminación para que la autoridad deba velar? -/
  pudieranContener : Bool
  /-- a90.6 «según proceda por su ámbito territorial»: ¿procede el asesoramiento? -/
  procedePorAmbito : Bool
  /-- a90.6 «pudiera contener cláusulas discriminatorias»: ¿basta la mera posibilidad? -/
  pudieraContenerClausulas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].map fun e => ⟨a, b, c, d, e⟩

def normas (L : Lectura) : Normas Caso := [
  -- a90.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "las partes negociadoras",
    texto := "Los convenios colectivos a que se refiere esta ley han de formalizarse por escrito",
    supuesto := fun s => s.convenioColectivo, conducta := fun s => s.formalizadoPorEscrito },
  { id := "1.n2", modalidad := .nulidad,
    texto := "bajo sanción de nulidad",
    supuesto := fun s => s.convenioColectivo, conducta := fun s => !s.formalizadoPorEscrito },
  -- a90.2
  { id := "2.n1", modalidad := .obligacion, destinatario := "las partes negociadoras",
    texto := "Los convenios deberán ser presentados ante la autoridad laboral competente, a los solos efectos de registro, dentro del plazo de quince días a partir del momento en que las partes negociadoras lo firmen",
    supuesto := fun s => s.firmado,
    conducta := fun s => s.presentado && s.diasHastaPresentacion ≤ 15 },
  { id := "2.n2", modalidad := .efecto,
    texto := "Una vez registrado, el convenio será remitido al órgano público competente para su depósito",
    supuesto := fun s => s.registrado, conducta := fun s => s.remitidoADeposito },
  -- a90.3
  { id := "3.n1", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "se dispondrá por la autoridad laboral su publicación obligatoria y gratuita en el «Boletín Oficial del Estado» o en el correspondiente boletín oficial de la comunidad autónoma o de la provincia",
    supuesto := fun s => s.presentado,
    conducta := fun s => s.publicado && s.diasHastaPublicacion ≤ 20 },
  -- a90.4
  { id := "4.n1", modalidad := .efecto,
    texto := "El convenio entrará en vigor en la fecha en que acuerden las partes",
    supuesto := fun s => s.convenioColectivo, conducta := fun s => s.vigorEnFechaAcordada },
  -- a90.5
  -- ref: Ley 36/2011, de 10 de octubre, Reguladora de la Jurisdicción Social
  { id := "5.n1", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "se dirigirá de oficio a la jurisdicción social",
    supuesto := fun s => s.convenioColectivo &&
      (s.conculcaLegalidad || (s.lesionaInteresTerceros && L.lesionaGravemente)),
    conducta := fun s => s.dirigeAJurisdiccion },
  { id := "5.n2", modalidad := .obligacion, destinatario := "la jurisdicción social",
    texto := "la cual resolverá sobre las posibles deficiencias previa audiencia de las partes",
    supuesto := fun s => s.dirigeAJurisdiccion && s.audienciaPartes &&
      (s.deficienciasCiertas || L.deficienciasPosiblesBastan),
    conducta := fun s => s.resuelveDeficiencias },
  -- a90.6
  -- «Sin perjuicio de lo establecido en el apartado anterior»: remisión al a90.5, no excepción.
  { id := "6.n1", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "la autoridad laboral velará por el respeto al principio de igualdad en los convenios colectivos que pudieran contener discriminaciones, directas o indirectas, por razón de sexo",
    supuesto := fun s => s.convenioColectivo && (s.contieneDiscriminaciones || L.pudieranContener),
    conducta := fun s => s.velaIgualdad },
  { id := "6.n2", modalidad := .permiso, destinatario := "la autoridad laboral",
    texto := "podrá recabar el asesoramiento del Instituto de la Mujer y para la Igualdad de Oportunidades o de los organismos de igualdad de las comunidades autónomas, según proceda por su ámbito territorial",
    supuesto := fun s => s.convenioColectivo &&
      (s.contieneDiscriminaciones || L.pudieranContener) && L.procedePorAmbito,
    conducta := fun s => s.recabaAsesoramiento },
  -- ref: Ley 36/2011 art. 95.3. «según su ámbito territorial» sólo identifica el organismo
  -- competente y no varía la verdad de ninguna conducta: no se formaliza como Lectura.
  { id := "6.n3", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "lo pondrá en conocimiento del Instituto de la Mujer y para la Igualdad de Oportunidades o de los organismos de igualdad de las comunidades autónomas",
    supuesto := fun s => s.dirigeAJurisdiccion &&
      (s.contieneDiscriminaciones || L.pudieraContenerClausulas),
    conducta := fun s => s.pusoEnConocimiento }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Convenio no formalizado por escrito: infracción en toda lectura. -/
example : veredictoConforme { formalizadoPorEscrito := false } = .contradictorio := by decide +kernel

/-- …y nulidad en toda lectura. -/
example : veredictoEfecto "1.n2" { formalizadoPorEscrito := false } = .robusto := by decide +kernel

/-- Sin convenio colectivo no hay obligación de formalizar: conforme. -/
example : veredictoConforme { convenioColectivo := false, formalizadoPorEscrito := false }
  = .robusto := by decide +kernel

/-- Firmado pero no presentado: infracción en toda lectura. -/
example : veredictoConforme { firmado := true, presentado := false } = .contradictorio := by decide +kernel

/-- Registrado y remitido a depósito: efecto producido. -/
example : veredictoEfecto "2.n2" { registrado := true, remitidoADeposito := true }
  = .robusto := by decide +kernel

/-- Presentado al 16.º día: fuera del plazo de quince días. -/
example : veredictoConforme
    { firmado := true, presentado := true, diasHastaPresentacion := 16,
      publicado := true, diasHastaPublicacion := 5, velaIgualdad := true }
    = .contradictorio := by decide +kernel

/-- Presentado pero sin publicar: infracción en toda lectura. -/
example : veredictoConforme { presentado := true, publicado := false } = .contradictorio := by decide +kernel

/-- Publicado al 21.º día: fuera del plazo máximo de veinte. -/
example : veredictoConforme
    { presentado := true, publicado := true, diasHastaPublicacion := 21, velaIgualdad := true }
    = .contradictorio := by decide +kernel

/-- Publicado al 20.º día exacto: conforme. -/
example : veredictoConforme
    { presentado := true, publicado := true, diasHastaPublicacion := 20, velaIgualdad := true }
    = .robusto := by decide +kernel

/-- El convenio entra en vigor en la fecha acordada: efecto. -/
example : veredictoEfecto "4.n1" { vigorEnFechaAcordada := true } = .robusto := by decide +kernel

/-- Sin fecha acordada no hay efecto. -/
example : veredictoEfecto "4.n1" { vigorEnFechaAcordada := false } = .contradictorio := by decide +kernel

/-- No hay convenio colectivo, luego no hay vigor en fecha acordada. -/
example : veredictoEfecto "4.n1" { convenioColectivo := false, vigorEnFechaAcordada := true }
  = .contradictorio := by decide +kernel

/-- Lesiona el interés de terceros sin haber acudido a la jurisdicción: depende de si la
lesión es «grave». -/
example : veredictoConforme
    { lesionaInteresTerceros := true, dirigeAJurisdiccion := false, velaIgualdad := true }
    = .interpretativo := by decide +kernel

/-- Conculca la legalidad vigente y no se dirigió a la jurisdicción: infracción segura. -/
example : veredictoConforme
    { conculcaLegalidad := true, dirigeAJurisdiccion := false, velaIgualdad := true }
    = .contradictorio := by decide +kernel

/-- La jurisdicción no resuelve: depende de si bastan «las posibles deficiencias». -/
example : veredictoConforme
    { dirigeAJurisdiccion := true, audienciaPartes := true, deficienciasCiertas := false,
      resuelveDeficiencias := false, pusoEnConocimiento := true, velaIgualdad := true }
    = .interpretativo := by decide +kernel

/-- Deficiencias ciertas y no resueltas: infracción en toda lectura. -/
example : veredictoConforme
    { dirigeAJurisdiccion := true, audienciaPartes := true, deficienciasCiertas := true,
      resuelveDeficiencias := false, pusoEnConocimiento := true, velaIgualdad := true }
    = .contradictorio := by decide +kernel

/-- Convenio que contiene discriminaciones y la autoridad no vela: infracción segura. -/
example : veredictoConforme { contieneDiscriminaciones := true, velaIgualdad := false }
  = .contradictorio := by decide +kernel

/-- Contiene discriminaciones y vela: conforme. -/
example : veredictoConforme { contieneDiscriminaciones := true, velaIgualdad := true }
  = .robusto := by decide +kernel

/-- No contiene discriminaciones y no vela: depende de si «pudieran contener» basta. -/
example : veredictoConforme { contieneDiscriminaciones := false, velaIgualdad := false }
  = .interpretativo := by decide +kernel

/-- Se dirigió a la jurisdicción sin poner en conocimiento: depende de si «pudiera contener»
cláusulas discriminatorias basta. -/
example : veredictoConforme
    { dirigeAJurisdiccion := true, contieneDiscriminaciones := false,
      pusoEnConocimiento := false, velaIgualdad := true }
    = .interpretativo := by decide +kernel

end ET.A90
