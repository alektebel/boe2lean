import LexBOE
/-!
# ET art. 7 — Capacidad para contratar

Modelado:
* «Podrán contratar» es un permiso: nunca infringe; se comprueba si la norma *aplica*.
* El segundo párrafo de b) es un efecto automático: la autorización del representante
  legal queda extendida a los derechos, deberes y cesación del contrato.
* Los términos abiertos («de forma independiente», la remisión a la legislación
  específica de extranjería) se leen de `Lectura`; las referencias al Código Civil y a
  la legislación específica se comentan, no se resuelven (regla 6).
-/

namespace ET.A7
open LexBOE

/-- Hechos de una situación de capacidad para contratar. -/
structure Caso where
  contrata : Bool := false              -- la persona contrata la prestación de su trabajo
  -- a)
  plenaCapacidad : Bool := false        -- plena capacidad de obrar
  -- b)
  edad : Nat := 0                       -- años
  viveApartado : Bool := false          -- vive aparte de padres o tutores
  consentimientoPadresOTutores : Bool := false
  autorizacionPorQuienTieneACargo : Bool := false
  -- b) segundo párrafo
  capacidadLimitada : Bool := false
  representanteAutoriza : Bool := false
  autorizacionExpresa : Bool := false
  autorizacionTacita : Bool := false
  -- c)
  extranjero : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- b) «que vivan de forma independiente»: ¿vivir aparte de los padres o tutores
  constituye una forma de vida independiente? -/
  vidaIndependiente : Bool
  /-- c) «de acuerdo con lo dispuesto en la legislación específica sobre la materia»:
  ¿la persona extranjera reúne los requisitos de la legislación de extranjería? -/
  extranjeroConforme : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- a) «Quienes tengan plena capacidad de obrar conforme a lo dispuesto en el Código Civil»
  -- ref: Código Civil (capacidad de obrar); no se resuelve.
  { id := "n1", modalidad := .permiso, destinatario := "Quienes tengan plena capacidad de obrar",
    texto := "Podrán contratar la prestación de su trabajo",
    supuesto := fun s => s.plenaCapacidad, conducta := fun s => s.contrata },
  -- b) menores de 18 y mayores de 16, vida independiente y consentimiento o autorización
  { id := "n2", modalidad := .permiso,
    destinatario := "Los menores de dieciocho y mayores de dieciséis años",
    texto := "Los menores de dieciocho y mayores de dieciséis años, que vivan de forma independiente, con consentimiento de sus padres o tutores, o con autorización de la persona o institución que les tenga a su cargo",
    supuesto := fun s => s.edad > 16 && s.edad < 18 && s.viveApartado && L.vidaIndependiente &&
      (s.consentimientoPadresOTutores || s.autorizacionPorQuienTieneACargo),
    conducta := fun s => s.contrata },
  -- b) segundo párrafo: la autorización del representante legal se extiende al contrato
  { id := "n3", modalidad := .efecto, destinatario := "una persona de capacidad limitada",
    texto := "queda esta también autorizada para ejercitar los derechos y cumplir los deberes que se derivan de su contrato y para su cesación",
    supuesto := fun s => s.capacidadLimitada && s.representanteAutoriza &&
      (s.autorizacionExpresa || s.autorizacionTacita),
    conducta := fun _ => true },
  -- c) extranjeros, conforme a la legislación específica
  -- ref: legislación específica sobre extranjería y trabajo; no se resuelve.
  { id := "n4", modalidad := .permiso, destinatario := "Los extranjeros",
    texto := "Los extranjeros, de acuerdo con lo dispuesto en la legislación específica sobre la materia",
    supuesto := fun s => s.extranjero && L.extranjeroConforme, conducta := fun s => s.contrata }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L =>
    match (normas L).find? (fun n => n.id == id) with
    | some n => aplica (normas L) n s
    | none => false

/-- a) Persona con plena capacidad que contrata: el permiso aplica en toda lectura. -/
example : veredictoAplica "n1" { plenaCapacidad := true, contrata := true } = .robusto := by decide +kernel

/-- a) Sin plena capacidad, el permiso de n1 no llega a aplicar. -/
example : veredictoAplica "n1" { plenaCapacidad := false, contrata := true } = .contradictorio := by decide +kernel

/-- a) El artículo no impone deber alguno: cualquier situación es conforme. -/
example : veredictoConforme { plenaCapacidad := true, contrata := true } = .robusto := by decide +kernel

/-- b) Menor de 17 años, vive aparte y con consentimiento: aplicar n2 depende de si
«vivir de forma independiente» se cumple en la lectura. -/
example : veredictoAplica "n2"
    { edad := 17, viveApartado := true, consentimientoPadresOTutores := true, contrata := true }
    = .interpretativo := by decide +kernel

/-- b) Menor de 15 años: fuera de la franja (16, 18), n2 no aplica. -/
example : veredictoAplica "n2" { edad := 15, viveApartado := true, consentimientoPadresOTutores := true }
    = .contradictorio := by decide +kernel

/-- b) Menor de 17 que no vive de forma independiente (aun con consentimiento): n2 no aplica. -/
example : veredictoAplica "n2"
    { edad := 17, viveApartado := false, consentimientoPadresOTutores := true }
    = .contradictorio := by decide +kernel

/-- b) Autorización tácita del representante legal a persona de capacidad limitada:
se produce el efecto de n3. -/
example : veredictoEfecto "n3"
    { capacidadLimitada := true, representanteAutoriza := true, autorizacionTacita := true }
    = .robusto := by decide +kernel

/-- b) Sin autorización del representante legal, no se produce el efecto. -/
example : veredictoEfecto "n3"
    { capacidadLimitada := true, representanteAutoriza := false, autorizacionExpresa := true }
    = .contradictorio := by decide +kernel

/-- c) Persona extranjera que contrata: aplicar n4 depende de la legislación específica. -/
example : veredictoAplica "n4" { extranjero := true, contrata := true } = .interpretativo := by decide +kernel

/-- c) No extranjera: n4 no aplica. -/
example : veredictoAplica "n4" { extranjero := false, contrata := true } = .contradictorio := by decide +kernel

/-- c) Extranjera: un permiso no infringe, así que la situación es conforme en toda lectura. -/
example : veredictoConforme { extranjero := true, contrata := true } = .robusto := by decide +kernel

end ET.A7
