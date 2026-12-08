import LexBOE
/-!
# ET art. 78 — Lugar de reunión

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador: el ET cuenta meses
  de calendario).
* «las condiciones del mismo lo permiten» es un término abierto: se cuantifica sobre él.
* «será el centro de trabajo» se lee como norma prescriptiva (obligación), no como mera
  definición, para que el término abierto tenga efecto deóntico.
* En los casos de prueba del apartado 1 se desactiva `asambleaConvocada` (valor por defecto
  `true`) para aislar las normas del 78.1 de la obligación del 78.2 de facilitar el centro.
-/

namespace ET.A78
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de reunión/asamblea. -/
structure Caso where
  -- a78.1
  reunionConvocada : Bool := true
  lugarCentroTrabajo : Bool := true
  fueraHorasTrabajo : Bool := true
  acuerdoEmpresario : Bool := false
  -- a78.2
  asambleaConvocada : Bool := true
  facilitaCentro : Bool := false
  noCumpleDisposiciones : Bool := false   -- a) «no se cumplen las disposiciones de esta ley»
  diasDesdeUltimaReunion : Nat := 100     -- b) días desde la última reunión celebrada
  danosNoResarcidos : Bool := false       -- c) daños de reunión anterior sin resarcir/afianzar
  cierreLegal : Bool := false             -- d) cierre legal de la empresa
  reunionInformativaConvenio : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a78.1 «si las condiciones del mismo lo permiten»: ¿permiten las condiciones del
  centro de trabajo que la reunión se celebre en él? -/
  condicionesPermiten : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a78.1. «será» tiene valor prescriptivo (obligación), no mera definición.
  { id := "1.n1", modalidad := .obligacion,
    texto := "El lugar de reunión será el centro de trabajo",
    supuesto := fun s => s.reunionConvocada && L.condicionesPermiten,
    conducta := fun s => s.lugarCentroTrabajo },
  { id := "1.n2", modalidad := .obligacion,
    texto := "la misma tendrá lugar fuera de las horas de trabajo",
    supuesto := fun s => s.reunionConvocada,
    conducta := fun s => s.fueraHorasTrabajo },
  { id := "1.n3", modalidad := .permiso, excepcionDe := ["1.n2"],
    texto := "salvo acuerdo con el empresario",
    supuesto := fun s => s.acuerdoEmpresario,
    conducta := fun s => !s.fueraHorasTrabajo },
  -- a78.2
  { id := "2.n1", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario deberá facilitar el centro de trabajo para la celebración de la asamblea",
    supuesto := fun s => s.asambleaConvocada,
    conducta := fun s => s.facilitaCentro },
  -- ref: «las disposiciones de esta ley» (norma de la que el artículo forma parte)
  { id := "2.n2", modalidad := .permiso, excepcionDe := ["2.n1"],
    texto := "Si no se cumplen las disposiciones de esta ley.",
    supuesto := fun s => s.noCumpleDisposiciones,
    conducta := fun s => !s.facilitaCentro },
  { id := "2.n3", modalidad := .permiso, excepcionDe := ["2.n1"],
    texto := "Si hubiesen transcurrido menos de dos meses desde la última reunión celebrada.",
    supuesto := fun s => s.diasDesdeUltimaReunion < 2 * mes,
    conducta := fun s => !s.facilitaCentro },
  { id := "2.n4", modalidad := .permiso, excepcionDe := ["2.n1"],
    texto := "Si aún no se hubiese resarcido o afianzado el resarcimiento por los daños producidos en alteraciones ocurridas en alguna reunión anterior.",
    supuesto := fun s => s.danosNoResarcidos,
    conducta := fun s => !s.facilitaCentro },
  { id := "2.n5", modalidad := .permiso, excepcionDe := ["2.n1"],
    texto := "Cierre legal de la empresa.",
    supuesto := fun s => s.cierreLegal,
    conducta := fun s => !s.facilitaCentro },
  -- ref: «convenios colectivos» (convenio de aplicación). Excepciona la letra b) (2.n3):
  -- en reuniones informativas, el plazo de dos meses no exime de facilitar el centro.
  { id := "2.n6", modalidad := .efecto, excepcionDe := ["2.n3"],
    texto := "Las reuniones informativas sobre convenios colectivos que les sean de aplicación no estarán afectadas por lo establecido en la letra b).",
    supuesto := fun s => s.reunionInformativaConvenio,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Reunión dentro de las horas de trabajo y sin acuerdo: infringe 1.n2 en toda lectura. -/
example : veredictoConforme
    { asambleaConvocada := false, reunionConvocada := true, fueraHorasTrabajo := false }
    = .contradictorio := by decide +kernel

/-- Reunión fuera de las horas de trabajo: conforme. -/
example : veredictoConforme
    { asambleaConvocada := false, reunionConvocada := true, fueraHorasTrabajo := true }
    = .robusto := by decide +kernel

/-- Reunión en horas de trabajo con acuerdo del empresario: 1.n3 excepciona 1.n2. -/
example : veredictoConforme
    { asambleaConvocada := false, reunionConvocada := true, fueraHorasTrabajo := false,
      acuerdoEmpresario := true }
    = .robusto := by decide +kernel

/-- Si las condiciones «permiten» o no, la reunión debe celebrarse en el centro de trabajo:
el veredicto depende de la lectura. -/
example : veredictoConforme
    { asambleaConvocada := false, reunionConvocada := true, lugarCentroTrabajo := false }
    = .interpretativo := by decide +kernel

/-- Asamblea sin facilitar el centro y sin causa de excepción: infringe 2.n1. -/
example : veredictoConforme { asambleaConvocada := true, facilitaCentro := false } = .contradictorio := by decide +kernel

/-- Menos de dos meses desde la última reunión: 2.n3 excepciona 2.n1. -/
example : veredictoConforme { asambleaConvocada := true, facilitaCentro := false, diasDesdeUltimaReunion := 30 } = .robusto := by decide +kernel

/-- Cierre legal de la empresa: 2.n5 excepciona 2.n1. -/
example : veredictoConforme { asambleaConvocada := true, facilitaCentro := false, cierreLegal := true } = .robusto := by decide +kernel

/-- Reunión informativa sobre convenio: se produce el efecto 2.n6. -/
example : veredictoEfecto "2.n6" { reunionInformativaConvenio := true } = .robusto := by decide +kernel

/-- Reunión informativa: la letra b) no afecta, así que 2.n1 vuelve a infringirse. -/
example : veredictoConforme { asambleaConvocada := true, facilitaCentro := false, diasDesdeUltimaReunion := 30, reunionInformativaConvenio := true } = .contradictorio := by decide +kernel

end ET.A78
