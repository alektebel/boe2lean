import LexBOE
/-!
# ET art. 18 — Inviolabilidad de la persona del trabajador

Modelado:
* El permiso del primer párrafo («Solo podrán realizarse registros … cuando sean
  necesarios …») se toma de `L.sonNecesarios`; los demás hechos son campos de `Caso`.
* «al máximo» es un término abierto: una lectura exige respeto pleno, otra basta con
  que se respete. Se cuantifica sobre ambas en los veredictos.
-/

namespace ET.A18
open LexBOE

/-- Hechos de una situación de registro sobre la persona del trabajador. -/
structure Caso where
  hayRegistro : Bool := false
  protegePatrimonio : Bool := false
  dentroCentro : Bool := true
  enHorasTrabajo : Bool := true
  respetoDignidad : Bool := true
  respetoPleno : Bool := true
  posibleAsistencia : Bool := true
  hayRepresentante : Bool := true
  asistioRepresentante : Bool := false
  asistioOtroTrabajador : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a18 «cuando sean necesarios para la protección del patrimonio…»: ¿el registro es
  necesario en el sentido exigido por la norma? -/
  sonNecesarios : Bool
  /-- a18 «se respetará al máximo la dignidad e intimidad»: ¿el estándar exige respeto
  pleno (true) o basta con que se respete (false)? -/
  respetoAlMaximo : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .permiso,
    texto := "Solo podrán realizarse registros sobre la persona del trabajador, en sus taquillas y efectos particulares",
    supuesto := fun s => s.protegePatrimonio && s.dentroCentro && s.enHorasTrabajo && L.sonNecesarios,
    conducta := fun s => s.hayRegistro },
  { id := "n2", modalidad := .obligacion,
    texto := "se respetará al máximo la dignidad e intimidad del trabajador",
    supuesto := fun s => s.hayRegistro,
    conducta := fun s => if L.respetoAlMaximo then s.respetoPleno else s.respetoDignidad },
  { id := "n3", modalidad := .obligacion,
    texto := "se contará con la asistencia de un representante legal de los trabajadores",
    supuesto := fun s => s.hayRegistro && s.posibleAsistencia && s.hayRepresentante,
    conducta := fun s => s.asistioRepresentante },
  { id := "n4", modalidad := .obligacion,
    texto := "en su ausencia del centro de trabajo, de otro trabajador de la empresa",
    supuesto := fun s => s.hayRegistro && s.posibleAsistencia && !s.hayRepresentante,
    conducta := fun s => s.asistioOtroTrabajador }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Registro que no respeta la dignidad en ninguna lectura: infracción de n2. -/
example : veredictoConforme
    { hayRegistro := true, respetoDignidad := false, respetoPleno := false,
      posibleAsistencia := false } = .contradictorio := by decide +kernel

/-- Registro que respeta la dignidad pero no «al máximo»: el veredicto depende de la
lectura de n2. -/
example : veredictoConforme
    { hayRegistro := true, respetoDignidad := true, respetoPleno := false,
      posibleAsistencia := false } = .interpretativo := by decide +kernel

/-- Registro conforme en toda lectura: respeto pleno y asistencia del representante. -/
example : veredictoConforme
    { hayRegistro := true, posibleAsistencia := true, hayRepresentante := true,
      asistioRepresentante := true } = .robusto := by decide +kernel

/-- Sin representante y sin otro trabajador: infracción de n4 en toda lectura. -/
example : veredictoConforme
    { hayRegistro := true, posibleAsistencia := true, hayRepresentante := false,
      asistioOtroTrabajador := false } = .contradictorio := by decide +kernel

/-- Con representante presente pero sin su asistencia: infracción de n3. -/
example : veredictoConforme
    { hayRegistro := true, posibleAsistencia := true, hayRepresentante := true,
      asistioRepresentante := false } = .contradictorio := by decide +kernel

end ET.A18
