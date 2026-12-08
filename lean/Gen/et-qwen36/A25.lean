import LexBOE
/-!
# ET art. 25 — Promoción económica

Modelado:
* Artículo de contenido blando: la promoción económica se remite al convenio colectivo o
  al contrato individual; el apartado 2 reserva los derechos adquiridos o en curso de
  adquisición.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* El apartado 2 se modela como `efecto` (los derechos que cualifican se mantienen sin
  perjuicio), y no como `definicion`, para que su producción sea comprobable en las
  pruebas.
-/

namespace ET.A25
open LexBOE

/-- Hechos de una situación de promoción económica. -/
structure Caso where
  /-- a1 «en función del trabajo desarrollado» (condición, no término abierto) -/
  trabajoDesarrollado : Bool := true
  /-- a1 el convenio colectivo o el contrato individual fijan términos -/
  terminosFijados : Bool := false
  /-- a1 la persona trabajadora recibe la promoción económica -/
  promocionConcedida : Bool := false
  /-- a2 derechos adquiridos -/
  derechosAdquiridos : Bool := false
  /-- a2 derechos en curso de adquisición -/
  derechosEnCursoAdquisicion : Bool := false
  /-- a2 el derecho se sitúa en el tramo temporal de la promoción -/
  enTramoPromocion : Bool := false
  /-- a2 el derecho se sitúa en el tramo temporal de adquisición -/
  enTramoAdquisicion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «en los términos fijados en convenio colectivo o contrato individual»: ¿los términos
  fijados por el convenio o el contrato conceden la promoción económica? -/
  terminosConcedenPromocion : Bool
  /-- a2 «derechos adquiridos o en curso de adquisición»: ¿el derecho de la persona
  trabajadora califica como adquirido o en curso de adquisición (frente a una mera
  expectativa)? -/
  derechosAdquiridosOEnCurso : Bool
  /-- a2 «en el tramo temporal correspondiente»: ¿el tramo correspondiente es el de la
  promoción (true) o el de adquisición del derecho (false)? -/
  tramoEsPromocion : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1. ref: convenio colectivo o contrato individual (fija los términos de la promoción)
  { id := "1.n1", modalidad := .derecho, destinatario := "El trabajador",
    texto := "podrá tener derecho a una promoción económica en los términos fijados en convenio colectivo o contrato individual",
    supuesto := fun s => s.trabajoDesarrollado && s.terminosFijados && L.terminosConcedenPromocion,
    conducta := fun s => s.promocionConcedida },
  -- a2. ref: ET art. 25.1 («lo dispuesto en el apartado anterior»).
  -- La reserva «sin perjuicio» no excepciona a 1.n1: convive con ella. Se modela como
  -- efecto para que su producción sea comprobable.
  { id := "2.n1", modalidad := .efecto,
    texto := "se entiende sin perjuicio de los derechos adquiridos o en curso de adquisición en el tramo temporal correspondiente",
    supuesto := fun s => (s.derechosAdquiridos || s.derechosEnCursoAdquisicion) && L.derechosAdquiridosOEnCurso,
    conducta := fun s => if L.tramoEsPromocion then s.enTramoPromocion else s.enTramoAdquisicion }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- a1: hay trabajo desarrollado y términos fijados, pero la promoción no se concede.
Sólo es infracción si los términos del convenio/contrato «conceden» la promoción. -/
example : veredictoConforme { trabajoDesarrollado := true, terminosFijados := true }
    = .interpretativo := by decide +kernel

/-- a1: sin trabajo desarrollado, no hay derecho en ninguna lectura. -/
example : veredictoConforme { trabajoDesarrollado := false, terminosFijados := true }
    = .robusto := by decide +kernel

/-- a1: derecho concedido y promoción entregada: conforme en toda lectura. -/
example : veredictoConforme
    { trabajoDesarrollado := true, terminosFijados := true, promocionConcedida := true }
    = .robusto := by decide +kernel

/-- a2: derechos adquiridos situados en el tramo de la promoción; el efecto se produce sólo
si además se lee que el tramo correspondiente es el de la promoción y que el derecho
«califica» como adquirido o en curso. -/
example : veredictoEfecto "2.n1" { derechosAdquiridos := true, enTramoPromocion := true }
    = .interpretativo := by decide +kernel

/-- a2: sin derechos adquiridos ni en curso de adquisición, no hay efecto en ninguna lectura. -/
example : veredictoEfecto "2.n1"
    { derechosAdquiridos := false, derechosEnCursoAdquisicion := false }
    = .contradictorio := by decide +kernel

/-- a2: hay derechos, pero no en ningún tramo temporal: el efecto no se produce en ninguna
lectura. -/
example : veredictoEfecto "2.n1"
    { derechosAdquiridos := true, enTramoPromocion := false, enTramoAdquisicion := false }
    = .contradictorio := by decide +kernel

end ET.A25
