import LexBOE
/-!
# Disposición adicional decimoctava ET — Discrepancias en materia de conciliación

Modelado:
* El artículo es un único párrafo (apartado 0) con una sola regla: las discrepancias sobre
  derechos de conciliación reconocidos legal o convencionalmente se resuelven por la
  jurisdicción social. Se modela como `efecto` (atribución de competencia), no como
  infracción.
* Los términos abiertos («discrepancias», «derechos de conciliación…») son `Bool` de
  `Lectura`; los veredictos cuantifican sobre ellos.
* El procedimiento concreto (art. 139 LRJS) es referencia a otra ley: no se formaliza.
-/

namespace ET.Dadecimoctava
open LexBOE

/-- Hechos de una situación de discrepancia en materia de conciliación. -/
structure Caso where
  hayControversia : Bool := false
  entreEmpresarioYTrabajador : Bool := true
  derechoReconocidoLegal : Bool := false
  derechoReconocidoConvencionalmente : Bool := false
  resueltaPorJurisdiccionSocial : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «Las discrepancias que surjan entre empresarios y trabajadores»: ¿qué controversia
  cuenta como «discrepancia» en el sentido del precepto? -/
  esDiscrepancia : Bool
  /-- «derechos de conciliación de la vida personal, familiar y laboral»: ¿el derecho en
  discusión integra la categoría abierta de derechos de conciliación? -/
  esDerechoConciliacion : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- ref: Ley 36/2011, de 10 de octubre, art. 139 (LRJS): el procedimiento concreto no se
  -- formaliza (norma de otra ley).
  { id := "0.n1", modalidad := .efecto, destinatario := "la jurisdicción social",
    texto := "se resolverán por la jurisdicción social a través del procedimiento establecido en el artículo 139 de la Ley 36/2011, de 10 de octubre, Reguladora de la Jurisdicción Social",
    supuesto := fun s => s.hayControversia && s.entreEmpresarioYTrabajador &&
      L.esDiscrepancia && L.esDerechoConciliacion &&
      (s.derechoReconocidoLegal || s.derechoReconocidoConvencionalmente),
    conducta := fun s => s.resueltaPorJurisdiccionSocial }
]

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Controversia sobre un derecho reconocido legalmente, ya encauzada por la jurisdicción
social: el efecto se produce sólo si la lectura reconoce la «discrepancia» y el
«derecho de conciliación». -/
example : veredictoEfecto "0.n1"
    { hayControversia := true, derechoReconocidoLegal := true,
      resueltaPorJurisdiccionSocial := true } = .interpretativo := by decide +kernel

/-- Sin controversia alguna: el efecto no se produce en ninguna lectura. -/
example : veredictoEfecto "0.n1" { } = .contradictorio := by decide +kernel

/-- Controversia sobre un derecho no reconocido ni legal ni convencionalmente: el supuesto
fracasa en toda lectura. -/
example : veredictoEfecto "0.n1"
    { hayControversia := true, resueltaPorJurisdiccionSocial := true }
    = .contradictorio := by decide +kernel

/-- Reconocimiento convencional: mismo resultado dependiente de la lectura. -/
example : veredictoEfecto "0.n1"
    { hayControversia := true, derechoReconocidoConvencionalmente := true,
      resueltaPorJurisdiccionSocial := true } = .interpretativo := by decide +kernel

/-- La única norma es un efecto: no hay infracción posible, conformidad en toda lectura. -/
example : veredictoConforme
    { hayControversia := true, derechoReconocidoLegal := true,
      resueltaPorJurisdiccionSocial := true } = .robusto := by decide +kernel

end ET.Dadecimoctava
