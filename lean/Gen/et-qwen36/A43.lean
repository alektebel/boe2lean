import LexBOE
/-!
# ET art. 43 — Cesión de trabajadores

Modelado:
* No hay duraciones ni cuantías relevantes en este artículo.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A43
open LexBOE

/-- Hechos de una situación de cesión de trabajadores. -/
structure Caso where
  -- a1
  contrataParaCesion : Bool := false
  travesDeETT : Bool := false
  ettAutorizada : Bool := false
  -- a2
  objetoContratosPuestaADisposicion : Bool := false
  cedenteCareceActividadOrganizacion : Bool := false
  cedenteCareceMedios : Bool := false
  cedenteNoEjerceFunciones : Bool := false
  -- a3
  infraccionApartadosAnteriores : Bool := false
  responsabilidadSolidaria : Bool := false
  -- a4
  trabajadorTrafficProhibido : Bool := false
  adquiereFijos : Bool := false
  antiguedadDesdeInicio : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «una mera puesta a disposición de los trabajadores»: ¿el objeto de los contratos se
  limita a una mera puesta a disposición? -/
  meraPuestaADisposicion : Bool
  /-- a2 «propia y estable»: ¿la actividad o organización de la cedente es propia y estable? -/
  actividadPropiaEstable : Bool
  /-- a2 «los medios necesarios para el desarrollo de su actividad»: ¿la cedente cuenta con
  los medios necesarios? -/
  mediosNecesarios : Bool
  /-- a2 «las funciones inherentes a su condición de empresario»: ¿la cedente ejerce las
  funciones inherentes? -/
  funcionesInherentes : Bool
  /-- a4 «en condiciones ordinarias»: ¿los derechos se fijan en condiciones ordinarias? -/
  condicionesOrdinarias : Bool
  /-- a4 «equivalente puesto de trabajo»: ¿el puesto de la cesionaria es equivalente? -/
  puestoEquivalente : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1. -- ref: legislación sobre ETT («en los términos que legalmente se establezcan»)
  { id := "1.n1", modalidad := .prohibicion,
    texto := "solo podrá efectuarse a través de empresas de trabajo temporal debidamente autorizadas",
    supuesto := fun s => s.contrataParaCesion,
    conducta := fun s => !(s.travesDeETT && s.ettAutorizada) },
  -- a2. -- ref: ET art. 43.2 (definición de cesión ilegal)
  { id := "2.n1", modalidad := .efecto,
    texto := "se entiende que se incurre en la cesión ilegal de trabajadores",
    supuesto := fun s => s.objetoContratosPuestaADisposicion && L.meraPuestaADisposicion,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .efecto,
    texto := "se entiende que se incurre en la cesión ilegal de trabajadores",
    supuesto := fun s => s.cedenteCareceActividadOrganizacion && L.actividadPropiaEstable,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .efecto,
    texto := "se entiende que se incurre en la cesión ilegal de trabajadores",
    supuesto := fun s => s.cedenteCareceMedios && L.mediosNecesarios,
    conducta := fun _ => true },
  { id := "2.n4", modalidad := .efecto,
    texto := "se entiende que se incurre en la cesión ilegal de trabajadores",
    supuesto := fun s => s.cedenteNoEjerceFunciones && L.funcionesInherentes,
    conducta := fun _ => true },
  -- a3. -- ref: ET art. 43.1 y 43.2 («lo señalado en los apartados anteriores»)
  { id := "3.n1", modalidad := .obligacion, destinatario := "Los empresarios, cedente y cesionario",
    texto := "responderán solidariamente de las obligaciones contraídas con los trabajadores y con la Seguridad Social",
    supuesto := fun s => s.infraccionApartadosAnteriores,
    conducta := fun s => s.responsabilidadSolidaria },
  -- NO FORMALIZADO: «sin perjuicio de las demás responsabilidades, incluso penales, que
  -- procedan por dichos actos» es una salvedad, no una consecuencia automática.
  -- a4. -- ref: ET art. 43.2 («cesión ilegal»)
  { id := "4.n1", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "tendrán derecho a adquirir la condición de fijos, a su elección, en la empresa cedente o cesionaria",
    supuesto := fun s => s.trabajadorTrafficProhibido,
    conducta := fun s => s.adquiereFijos },
  { id := "4.n2", modalidad := .efecto,
    texto := "serán los que correspondan en condiciones ordinarias a un trabajador que preste servicios en el mismo o equivalente puesto de trabajo",
    supuesto := fun s => s.trabajadorTrafficProhibido && L.condicionesOrdinarias && L.puestoEquivalente,
    conducta := fun _ => true },
  { id := "4.n3", modalidad := .definicion,
    texto := "la antigüedad se computará desde el inicio de la cesión ilegal",
    supuesto := fun s => s.trabajadorTrafficProhibido,
    conducta := fun s => s.antiguedadDesdeInicio }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Contratación para cesión sin pasar por ETT autorizada: infracción en toda lectura. -/
example : veredictoConforme { contrataParaCesion := true } = .contradictorio := by decide +kernel

/-- Contratación para cesión a través de ETT debidamente autorizada: conforme. -/
example : veredictoConforme { contrataParaCesion := true, travesDeETT := true, ettAutorizada := true } = .robusto := by decide +kernel

/-- Sin contratación para cesión: conforme en toda lectura. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- Objeto limitado a puesta a disposición: la cesión ilegal depende de si es «mera». -/
example : veredictoEfecto "2.n1" { objetoContratosPuestaADisposicion := true } = .interpretativo := by decide +kernel

/-- Cedente carece de actividad u organización: depende de si es «propia y estable». -/
example : veredictoEfecto "2.n2" { cedenteCareceActividadOrganizacion := true } = .interpretativo := by decide +kernel

/-- Sin circunstancia alguna: no se produce efecto en ninguna lectura. -/
example : veredictoEfecto "2.n1" { } = .contradictorio := by decide +kernel

/-- Infracción de los apartados anteriores: responsabilidad solidaria obligatoria. -/
example : veredictoConforme { infraccionApartadosAnteriores := true } = .contradictorio := by decide +kernel

/-- Infracción con responsabilidad solidaria cumplida: conforme. -/
example : veredictoConforme { infraccionApartadosAnteriores := true, responsabilidadSolidaria := true } = .robusto := by decide +kernel

/-- Sin infracción de los apartados anteriores: conforme. -/
example : veredictoConforme { infraccionApartadosAnteriores := false } = .robusto := by decide +kernel

/-- Trabajador sometido a tráfico prohibido: derecho a adquirir la condición de fijos. -/
example : veredictoConforme { trabajadorTrafficProhibido := true } = .contradictorio := by decide +kernel

/-- Trabajador con condición de fijo adquirida: conforme (el efecto de a4.n2 depende de la lectura). -/
example : veredictoConforme { trabajadorTrafficProhibido := true, adquiereFijos := true } = .robusto := by decide +kernel

/-- Derechos en condiciones ordinarias: el efecto depende de cómo se lean los términos abiertos. -/
example : veredictoEfecto "4.n2" { trabajadorTrafficProhibido := true } = .interpretativo := by decide +kernel

end ET.A43
