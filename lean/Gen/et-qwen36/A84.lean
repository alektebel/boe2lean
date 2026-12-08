import LexBOE
/-!
# ET art. 84 — Concurrencia

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las seis materias del apartado 2 (letras a) a f)) se modelan con un único `Bool`
  `materiaPrioridad` (simplificación del formalizador: el artículo las enumera tasadas).
* «nominativamente identificadas» (a2, convenios de grupo) no se modela como campo
  propio; se da por satisfecho cuando existe el convenio de grupo.
-/

namespace ET.A84
open LexBOE

/-- Hechos de una situación de concurrencia de convenios. -/
structure Caso where
  -- a1
  convenioColectivoVigente : Bool := false
  convenioDistinto : Bool := false
  afectado : Bool := false
  pactoEnContrario : Bool := false
  pactoConforme832 : Bool := false
  materiaApartado2 : Bool := false
  -- a2
  convenioEmpresa : Bool := false
  materiaPrioridad : Bool := false
  convenioGrupoEmpresas : Bool := false
  empresasVinculadas : Bool := false
  acuerdo832 : Bool := false
  acuerdo832Prioridad : Bool := false
  -- a3
  ambitoCCAA : Bool := false
  legitimacion : Bool := false
  respaldoMayorias : Bool := false
  convenioCCAA : Bool := false
  -- a4
  convenioProvincial : Bool := false
  acuerdoInterprofesional : Bool := false
  acuerdoConforme832 : Bool := false
  -- a5
  supuestosAnteriores : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «empresas vinculadas por razones organizativas o productivas»: ¿las razones de
  la vinculación son organizativas o productivas? -/
  razonesVinculacion : Bool
  /-- a3 y a4 «su regulación resulte más favorable para las personas trabajadoras que la
  fijada en los convenios o acuerdos estatales»: ¿lo es? -/
  regulacionMasFavorable : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .prohibicion,
    texto := "no podrá ser afectado por lo dispuesto en convenios de ámbito distinto",
    supuesto := fun s => s.convenioColectivoVigente && s.convenioDistinto,
    conducta := fun s => s.afectado },
  -- ref: ET art. 83.2
  { id := "1.n2", modalidad := .permiso, excepcionDe := ["1.n1"],
    texto := "salvo pacto en contrario, negociado conforme a lo dispuesto en el artículo 83.2",
    supuesto := fun s => s.pactoEnContrario && s.pactoConforme832,
    conducta := fun _ => true },
  { id := "1.n3", modalidad := .permiso, excepcionDe := ["1.n1"],
    texto := "y salvo lo previsto en el apartado siguiente",
    supuesto := fun s => s.materiaApartado2,
    conducta := fun _ => true },
  -- a2
  { id := "2.n1", modalidad := .efecto,
    texto := "tendrá prioridad aplicativa respecto del convenio sectorial estatal, autonómico o de ámbito inferior en las siguientes materias",
    supuesto := fun s => s.convenioEmpresa && s.materiaPrioridad,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .permiso,
    texto := "que podrá negociarse en cualquier momento de la vigencia de convenios colectivos de ámbito superior",
    supuesto := fun s => s.convenioEmpresa,
    conducta := fun _ => true },
  -- ref: ET art. 87.1
  { id := "2.n3", modalidad := .efecto,
    texto := "Igual prioridad aplicativa tendrán en estas materias los convenios colectivos para un grupo de empresas o una pluralidad de empresas vinculadas por razones organizativas o productivas y nominativamente identificadas a que se refiere el artículo 87.1",
    supuesto := fun s => s.convenioGrupoEmpresas && s.empresasVinculadas && L.razonesVinculacion,
    conducta := fun _ => true },
  -- ref: ET art. 83.2
  { id := "2.n4", modalidad := .prohibicion,
    texto := "no podrán disponer de la prioridad aplicativa prevista en este apartado",
    supuesto := fun s => s.acuerdo832,
    conducta := fun s => s.acuerdo832Prioridad },
  -- a3
  -- ref: ET arts. 87 y 88
  { id := "3.n1", modalidad := .permiso,
    destinatario := "los sindicatos y las asociaciones empresariales",
    texto := "podrán negociar convenios colectivos y acuerdos interprofesionales de comunidad autónoma",
    supuesto := fun s => s.ambitoCCAA && s.legitimacion,
    conducta := fun _ => true },
  { id := "3.n2", modalidad := .efecto,
    texto := "tendrán prioridad aplicativa sobre cualquier otro convenio sectorial o acuerdo de ámbito estatal",
    supuesto := fun s => s.ambitoCCAA && s.legitimacion && s.respaldoMayorias && s.convenioCCAA && L.regulacionMasFavorable,
    conducta := fun _ => true },
  -- a4
  -- ref: ET art. 83.2
  -- Modelado como efecto: la consecuencia regulada es la prioridad aplicativa (el
  -- «podrán» introduce la regla, pero el efecto jurídico es la prioridad). El hint
  -- sugería permiso; con efecto el veredicto sobre la prioridad es verificable.
  { id := "4.n1", modalidad := .efecto,
    destinatario := "los convenios colectivos provinciales",
    texto := "Podrán tener la misma prioridad aplicativa prevista en el apartado anterior",
    supuesto := fun s => s.convenioProvincial && s.acuerdoInterprofesional && s.acuerdoConforme832 && L.regulacionMasFavorable,
    conducta := fun _ => true },
  -- a5
  { id := "5.n1", modalidad := .definicion,
    texto := "se considerarán materias no negociables el periodo de prueba, las modalidades de contratación, la clasificación profesional, la jornada máxima anual de trabajo, el régimen disciplinario, las normas mínimas en materia de prevención de riesgos laborales y la movilidad geográfica",
    supuesto := fun s => s.supuestosAnteriores,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- Apartado 1

/-- Convenio colectivo afectado por un convenio de ámbito distinto, sin pacto en
contrario: infracción en toda lectura. -/
example : veredictoConforme
    { convenioColectivoVigente := true, convenioDistinto := true, afectado := true }
    = .contradictorio := by decide +kernel

/-- Idem, pero con pacto en contrario negociado conforme al art. 83.2: la excepción
1.n1 lo exceptúa y la situación es conforme. -/
example : veredictoConforme
    { convenioColectivoVigente := true, convenioDistinto := true, afectado := true,
      pactoEnContrario := true, pactoConforme832 := true }
    = .robusto := by decide +kernel

/-- La materia está prevista en el apartado siguiente: la excepción 1.n3 aplica y no
hay infracción. -/
example : veredictoConforme
    { convenioColectivoVigente := true, convenioDistinto := true, afectado := true,
      materiaApartado2 := true }
    = .robusto := by decide +kernel

-- Apartado 2

/-- Convenio de empresa en materia de las letras a) a f): se produce el efecto de
prioridad aplicativa en toda lectura. -/
example : veredictoEfecto "2.n1" { convenioEmpresa := true, materiaPrioridad := true }
    = .robusto := by decide +kernel

/-- Convenio de empresa fuera de las materias tasadas: no hay efecto en ninguna
lectura. -/
example : veredictoEfecto "2.n1" { convenioEmpresa := true, materiaPrioridad := false }
    = .contradictorio := by decide +kernel

/-- Un acuerdo del art. 83.2 que dispone la prioridad infringe la prohibición de 2.n4. -/
example : veredictoConforme { acuerdo832 := true, acuerdo832Prioridad := true }
    = .contradictorio := by decide +kernel

/-- Convenio de grupo de empresas con empresas vinculadas: la prioridad depende de si
las razones son «organizativas o productivas». -/
example : veredictoEfecto "2.n3"
    { convenioGrupoEmpresas := true, empresasVinculadas := true }
    = .interpretativo := by decide +kernel

-- Apartado 3

/-- Convenio de CCAA con todos los requisitos objetivos; la prioridad depende de si su
regulación «resulta más favorable». -/
example : veredictoEfecto "3.n2"
    { ambitoCCAA := true, legitimacion := true, respaldoMayorias := true, convenioCCAA := true }
    = .interpretativo := by decide +kernel

/-- Sin respaldo de las mayorías exigidas: no hay efecto en ninguna lectura. -/
example : veredictoEfecto "3.n2"
    { ambitoCCAA := true, legitimacion := true, respaldoMayorias := false, convenioCCAA := true }
    = .contradictorio := by decide +kernel

/-- Sin reunir los requisitos de legitimación: no hay efecto en ninguna lectura. -/
example : veredictoEfecto "3.n2"
    { ambitoCCAA := true, legitimacion := false, respaldoMayorias := true, convenioCCAA := true }
    = .contradictorio := by decide +kernel

-- Apartado 4

/-- Convenio provincial con acuerdo interprofesional autonómico conforme al art. 83.2:
la prioridad depende de si la regulación es «más favorable». -/
example : veredictoEfecto "4.n1"
    { convenioProvincial := true, acuerdoInterprofesional := true, acuerdoConforme832 := true }
    = .interpretativo := by decide +kernel

/-- Sin acuerdo interprofesional de ámbito autonómico: no hay efecto. -/
example : veredictoEfecto "4.n1"
    { convenioProvincial := true, acuerdoInterprofesional := false, acuerdoConforme832 := true }
    = .contradictorio := by decide +kernel

/-- Sin acuerdo suscrito conforme al art. 83.2: no hay efecto. -/
example : veredictoEfecto "4.n1"
    { convenioProvincial := true, acuerdoInterprofesional := true, acuerdoConforme832 := false }
    = .contradictorio := by decide +kernel

-- Apartado 5

/-- En los supuestos de los apartados anteriores se definen materias no negociables;
una definición nunca infringe, así que la situación es conforme. -/
example : veredictoConforme { supuestosAnteriores := true } = .robusto := by decide +kernel

/-- Fuera de los supuestos anteriores la definición no aplica; sigue siendo conforme. -/
example : veredictoConforme { supuestosAnteriores := false } = .robusto := by decide +kernel

/-- Combinado con los requisitos del apartado 3: la definición no infringe y el efecto
de prioridad tampoco; conforme en toda lectura. -/
example : veredictoConforme
    { supuestosAnteriores := true, ambitoCCAA := true, legitimacion := true,
      respaldoMayorias := true, convenioCCAA := true }
    = .robusto := by decide +kernel

end ET.A84
