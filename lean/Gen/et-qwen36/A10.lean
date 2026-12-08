import LexBOE
/-!
# ET art. 10 — Trabajo en común y contrato de grupo

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* El término abierto principal es «las obligaciones inherentes a dicha representación»
  (a10.2): qué obligaciones son inherentes a la representación del jefe de grupo.
-/

namespace ET.A10
open LexBOE

/-- Hechos de una situación de trabajo en común o contrato de grupo. -/
structure Caso where
  -- a10.1
  trabajoEnComun : Bool := false
  conservaDerechosDeberes : Bool := true
  -- a10.2
  contratoGrupoTotalidad : Bool := false
  tieneDerechosDeberesIndividuales : Bool := false
  ostentaRepresentacion : Bool := false
  respondeObligaciones : Bool := false
  -- a10.3
  pactoEscrito : Bool := false
  asociaAuxiliar : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a10.2 «las obligaciones inherentes a dicha representación»: ¿qué obligaciones son
  inherentes a la representación del jefe de grupo? -/
  inherente : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a10.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "conservará respecto de cada uno, individualmente, sus derechos y deberes",
    supuesto := fun s => s.trabajoEnComun,
    conducta := fun s => s.conservaDerechosDeberes },
  -- a10.2
  { id := "2.n1", modalidad := .prohibicion, destinatario := "el empresario",
    texto := "no tendrá frente a cada uno de sus miembros los derechos y deberes que como tal le competen",
    supuesto := fun s => s.contratoGrupoTotalidad,
    conducta := fun s => s.tieneDerechosDeberesIndividuales },
  { id := "2.n2", modalidad := .obligacion, destinatario := "El jefe del grupo",
    texto := "El jefe del grupo ostentará la representación de los que lo integren",
    supuesto := fun s => s.contratoGrupoTotalidad,
    conducta := fun s => s.ostentaRepresentacion },
  { id := "2.n3", modalidad := .obligacion, destinatario := "El jefe del grupo",
    texto := "respondiendo de las obligaciones inherentes a dicha representación",
    supuesto := fun s => s.contratoGrupoTotalidad,
    conducta := fun s => s.respondeObligaciones || !L.inherente },
  -- a10.3
  { id := "3.n1", modalidad := .efecto, destinatario := "el empresario de aquel",
    texto := "el empresario de aquel lo será también de este",
    supuesto := fun s => s.pactoEscrito && s.asociaAuxiliar,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Trabajo en común, el empresario conserva derechos y deberes: conforme. -/
example : veredictoConforme { trabajoEnComun := true, conservaDerechosDeberes := true } = .robusto := by decide +kernel

/-- Trabajo en común, el empresario no conserva derechos y deberes: infracción. -/
example : veredictoConforme { trabajoEnComun := true, conservaDerechosDeberes := false } = .contradictorio := by decide +kernel

/-- Sin trabajo en común: la norma no aplica, conforme. -/
example : veredictoConforme { trabajoEnComun := false } = .robusto := by decide +kernel

/-- Contrato de grupo, el empresario no tiene derechos individuales, el jefe ostenta
representación y responde: conforme. -/
example : veredictoConforme { contratoGrupoTotalidad := true, tieneDerechosDeberesIndividuales := false, ostentaRepresentacion := true, respondeObligaciones := true } = .robusto := by decide +kernel

/-- Contrato de grupo, el empresario tiene derechos individuales: infracción de la
prohibición. -/
example : veredictoConforme { contratoGrupoTotalidad := true, tieneDerechosDeberesIndividuales := true } = .contradictorio := by decide +kernel

/-- Contrato de grupo, el jefe ostenta representación pero no responde: depende de si
las obligaciones son «inherentes». -/
example : veredictoConforme { contratoGrupoTotalidad := true, ostentaRepresentacion := true, respondeObligaciones := false } = .interpretativo := by decide +kernel

/-- Pacto escrito y auxiliar asociado: el empresario de aquel es también de este. -/
example : veredictoEfecto "3.n1" { pactoEscrito := true, asociaAuxiliar := true } = .robusto := by decide +kernel

/-- Sin pacto escrito: el efecto no se produce. -/
example : veredictoEfecto "3.n1" { pactoEscrito := false, asociaAuxiliar := true } = .contradictorio := by decide +kernel

/-- Sin auxiliar asociado: el efecto no se produce. -/
example : veredictoEfecto "3.n1" { pactoEscrito := true, asociaAuxiliar := false } = .contradictorio := by decide +kernel

end ET.A10
