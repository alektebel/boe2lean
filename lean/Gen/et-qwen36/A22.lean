import LexBOE
/-!
# ET art. 22 — Sistema de clasificación profesional

Modelado:
* No hay duraciones ni cuantías; los hechos son calificaciones booleanas.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Los apartados 2.n1 (definición) y 2.n2 (permiso) nunca infringen por semántica de
  `LexBOE`; se incluyen por trazabilidad y sus términos abiertos se leen de `L`.
-/

namespace ET.A22
open LexBOE

/-- Hechos de una situación de clasificación profesional. -/
structure Caso where
  -- a22.1
  hayTrabajadores : Bool := true
  sistemaEstablecido : Bool := false
  -- a22.2 / a22.3
  hayGrupos : Bool := true
  incluyeDistintasTareas : Bool := false
  -- a22.3
  definicionAjustada : Bool := false
  cumpleArt28 : Bool := false
  -- a22.4
  acuerdoTrabajadorEmpresario : Bool := false
  grupoAsignado : Bool := false
  contenidoEstablecido : Bool := false
  polivalenciaFuncional : Bool := false
  funcionesMasDeUnGrupo : Bool := false
  equiparacionSegunMayorTiempo : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a22.2 «agrupe unitariamente las aptitudes profesionales, titulaciones y contenido
  general de la prestación»: ¿la agrupación debe ser estrictamente unitaria? -/
  unitariamente : Bool
  /-- a22.2 «contenido general de la prestación»: ¿qué alcance tiene el contenido general? -/
  contenidoGeneral : Bool
  /-- a22.3 «criterios y sistemas que… tengan como objeto garantizar la ausencia de
  discriminación»: ¿son adecuados los criterios y sistemas? -/
  criteriosAdecuados : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a22.1
  { id := "1.n1", modalidad := .obligacion,
    destinatario := "la empresa y los representantes de los trabajadores",
    texto := "se establecerá el sistema de clasificación profesional de los trabajadores por medio de grupos profesionales",
    supuesto := fun s => s.hayTrabajadores,
    conducta := fun s => s.sistemaEstablecido },
  -- a22.2 (definición: nunca infringe)
  { id := "2.n1", modalidad := .definicion,
    texto := "el que agrupe unitariamente las aptitudes profesionales, titulaciones y contenido general de la prestación",
    supuesto := fun s => s.hayGrupos,
    conducta := fun s => s.incluyeDistintasTareas && L.unitariamente },
  -- a22.2 (permiso: nunca infringe)
  { id := "2.n2", modalidad := .permiso,
    texto := "podrá incluir distintas tareas, funciones, especialidades profesionales o responsabilidades asignadas al trabajador",
    supuesto := fun s => s.hayGrupos,
    conducta := fun s => s.incluyeDistintasTareas && L.contenidoGeneral },
  -- a22.3
  { id := "3.n1", modalidad := .obligacion,
    texto := "tengan como objeto garantizar la ausencia de discriminación, tanto directa como indirecta, entre mujeres y hombres",
    supuesto := fun s => s.hayGrupos,
    conducta := fun s => s.definicionAjustada && L.criteriosAdecuados },
  -- ref: ET art. 28.1
  { id := "3.n2", modalidad := .obligacion,
    texto := "cumplirán con lo previsto en el artículo 28.1",
    supuesto := fun s => s.hayGrupos,
    conducta := fun s => s.cumpleArt28 },
  -- a22.4
  { id := "4.n1", modalidad := .efecto,
    destinatario := "el trabajador y el empresario",
    texto := "se asignará al trabajador un grupo profesional",
    supuesto := fun s => s.acuerdoTrabajadorEmpresario,
    conducta := fun s => s.grupoAsignado },
  { id := "4.n2", modalidad := .efecto,
    destinatario := "el trabajador y el empresario",
    texto := "se establecerá como contenido de la prestación laboral objeto del contrato de trabajo la realización de todas las funciones correspondientes al grupo profesional asignado o solamente de alguna de ellas",
    supuesto := fun s => s.acuerdoTrabajadorEmpresario,
    conducta := fun s => s.contenidoEstablecido },
  { id := "4.n3", modalidad := .efecto,
    texto := "la equiparación se realizará en virtud de las funciones que se desempeñen durante mayor tiempo",
    supuesto := fun s => s.polivalenciaFuncional || s.funcionesMasDeUnGrupo,
    conducta := fun s => s.equiparacionSegunMayorTiempo }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoInfraccion (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- a22.1
example : veredictoInfraccion "1.n1" { sistemaEstablecido := true } = .contradictorio := by decide +kernel
example : veredictoInfraccion "1.n1" { sistemaEstablecido := false } = .robusto := by decide +kernel
example : veredictoInfraccion "1.n1" { hayTrabajadores := false, sistemaEstablecido := false } = .contradictorio := by decide +kernel

-- a22.2
example : veredictoInfraccion "2.n1" { } = .contradictorio := by decide +kernel
example : veredictoInfraccion "2.n2" { incluyeDistintasTareas := true } = .contradictorio := by decide +kernel
example : veredictoInfraccion "2.n1" { hayGrupos := false } = .contradictorio := by decide +kernel

-- a22.3
example : veredictoInfraccion "3.n1" { definicionAjustada := false, cumpleArt28 := true } = .robusto := by decide +kernel
example : veredictoInfraccion "3.n1" { definicionAjustada := true, cumpleArt28 := true } = .interpretativo := by decide +kernel
example : veredictoInfraccion "3.n2" { definicionAjustada := true, cumpleArt28 := false } = .robusto := by decide +kernel

-- a22.4
example : veredictoEfecto "4.n1" { acuerdoTrabajadorEmpresario := true, grupoAsignado := true } = .robusto := by decide +kernel
example : veredictoEfecto "4.n3" { polivalenciaFuncional := true, equiparacionSegunMayorTiempo := true } = .robusto := by decide +kernel
example : veredictoEfecto "4.n3" { funcionesMasDeUnGrupo := true, equiparacionSegunMayorTiempo := false } = .contradictorio := by decide +kernel

end ET.A22
