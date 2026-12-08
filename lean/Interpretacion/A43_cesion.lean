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

/-!
# Capa de interpretación: cesión ilegal (ET art. 43.2)

Doctrina de la Sala Cuarta del Tribunal Supremo (unificación de doctrina). Citas verificadas sólo
en fuentes secundarias (vLex, blogs laboralistas); pendiente de cotejo en CENDOJ y del abogado:

* STS 458/2023, 28-06-2023 (rcud 2753/2020) y STS 957/2023, 8-11-2023 (rcud 4266/2020), que siguen a
  STS 30/2022, 12-01-2022 (rcud 1903/2020): lo decisivo es si hay «mera puesta a disposición» o si la
  contratista, como verdadero empresario, mantiene el control, la organización y la dirección de la
  actividad de sus trabajadores.
* STS 873/2019, 17-12-2019: que la contratista sea una empresa real no excluye la cesión ilegal.

Efecto: los términos abiertos «mera puesta a disposición» y «funciones inherentes a su condición de
empresario» dejan de ser libres y pasan a depender de un hecho nuevo, `contratistaDirige`.
La realidad de la empresa (`empresaReal`) no restringe ninguna lectura.

Aviso sobre la formalización automática: el comentario de `mediosNecesarios` pregunta «¿cuenta con
los medios?», pero la regla 2.n3 lo usa como «¿cuenta esa carencia?» (`cedenteCareceMedios &&
L.mediosNecesarios`). Documentación y uso no coinciden; aquí se sigue el uso.
-/
namespace ET.A43.Doctrina
open LexBOE

structure Hechos where
  caso : Caso
  /-- La contratista mantiene el control, la organización y la dirección de la actividad. -/
  contratistaDirige : Bool
  /-- La contratista es una empresa real, con existencia y actividad propias. -/
  empresaReal : Bool := true

/-- Lecturas compatibles con la doctrina del TS para estos hechos. -/
def admite (h : Hechos) (L : Lectura) : Bool :=
  L.meraPuestaADisposicion == !h.contratistaDirige && L.funcionesInherentes == !h.contratistaDirige

def cesionIlegal (h : Hechos) : Option Veredicto :=
  veredictoBajo (admite h) fun L => (efectos (normas L) h.caso).contains "2.n1"

def contrata : Caso := { objetoContratosPuestaADisposicion := true }

/-- Sólo con el texto, que haya cesión ilegal depende de la interpretación. -/
example : veredictoEfecto "2.n1" contrata = .interpretativo := by decide +kernel

/-- Con la doctrina: empresa real que no dirige a sus trabajadores → cesión ilegal en toda lectura
admitida (STS 873/2019: ser empresa real no basta). -/
example : cesionIlegal { caso := contrata, contratistaDirige := false, empresaReal := true }
    = some .robusto := by decide +kernel

/-- Con la doctrina: la contratista dirige y organiza → no hay cesión por 2.n1. -/
example : cesionIlegal { caso := contrata, contratistaDirige := true } = some .contradictorio := by decide +kernel

end ET.A43.Doctrina
