import LexBOE
/-!
# ET art. 54 — Despido disciplinario

Modelado:
* El apartado 1 es un permiso condicional: el empresario «podrá» extinguir el contrato
  mediante despido, pero sólo si el incumplimiento del trabajador es «grave y culpable».
  Ese término abierto se lee de `L`.
* El apartado 2 enumera conductas que «se considerarán incumplimientos contractuales».
  Se formalizan como `efecto` (consecuencia jurídica automática de clasificación) para
  que puedan producir efectos verificables en los casos de prueba. Cada término abierto
  («repetidas», «injustificadas», «indisciplina», «ofensas», «buena fe», «abuso de
  confianza», «continuada», «rendimiento normal», «habitual», «repercuten») se lee de `L`.
* No hay dinero ni duraciones en el artículo, así que no se definen `mes` ni `Centimos`.
-/

namespace ET.A54
open LexBOE

/-- Hechos de una situación de despido disciplinario. -/
structure Caso where
  -- a1
  despidoEmpresarial : Bool := false
  extincionContrato : Bool := false
  incumplimientoTrabajador : Bool := false
  -- a2.a
  faltasAsistenciaOPuntualidad : Bool := false
  -- a2.b
  indisciplinaODesobediencia : Bool := false
  -- a2.c
  ofensasRealizadas : Bool := false
  -- a2.d
  transgresionBuenaFe : Bool := false
  abusoConfianza : Bool := false
  -- a2.e
  disminucionRendimiento : Bool := false
  -- a2.f
  embriaguezToxicomania : Bool := false
  -- a2.g
  acoso : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición de wording vago o discrecional. -/
structure Lectura where
  /-- a1 «incumplimiento grave y culpable del trabajador» -/
  graveCulpable : Bool
  /-- a2.a «faltas repetidas» -/
  repetidas : Bool
  /-- a2.a «e injustificadas» -/
  injustificadas : Bool
  /-- a2.b «La indisciplina» -/
  indisciplina : Bool
  /-- a2.c «Las ofensas» -/
  ofensas : Bool
  /-- a2.d «transgresión de la buena fe contractual» -/
  buenaFe : Bool
  /-- a2.d «el abuso de confianza» -/
  abusoConfianza : Bool
  /-- a2.e «disminución continuada» -/
  continuada : Bool
  /-- a2.e «rendimiento de trabajo normal o pactado» -/
  rendimientoNormal : Bool
  /-- a2.f «embriaguez habitual» -/
  habitual : Bool
  /-- a2.f «si repercuten negativamente en el trabajo» -/
  repercuten : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos :=
    [true, false].flatMap fun a =>
    [true, false].flatMap fun b =>
    [true, false].flatMap fun c =>
    [true, false].flatMap fun d =>
    [true, false].flatMap fun e =>
    [true, false].flatMap fun f =>
    [true, false].flatMap fun g =>
    [true, false].flatMap fun h =>
    [true, false].flatMap fun i =>
    [true, false].flatMap fun j =>
    [true, false].map fun k =>
      ⟨a, b, c, d, e, f, g, h, i, j, k⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .permiso, destinatario := "el empresario",
    texto := "El contrato de trabajo podrá extinguirse por decisión del empresario, mediante despido basado en un incumplimiento grave y culpable del trabajador",
    supuesto := fun s => s.despidoEmpresarial && s.incumplimientoTrabajador && L.graveCulpable,
    conducta := fun s => s.extincionContrato },
  -- a2.a
  { id := "2.n1", modalidad := .efecto,
    texto := "Las faltas repetidas e injustificadas de asistencia o puntualidad al trabajo",
    supuesto := fun s => s.faltasAsistenciaOPuntualidad && L.repetidas && L.injustificadas,
    conducta := fun _ => true },
  -- a2.b
  { id := "2.n2", modalidad := .efecto,
    texto := "La indisciplina o desobediencia en el trabajo",
    supuesto := fun s => s.indisciplinaODesobediencia && L.indisciplina,
    conducta := fun _ => true },
  -- a2.c
  { id := "2.n3", modalidad := .efecto,
    texto := "Las ofensas verbales o físicas al empresario o a las personas que trabajan en la empresa o a los familiares que convivan con ellos",
    supuesto := fun s => s.ofensasRealizadas && L.ofensas,
    conducta := fun _ => true },
  -- a2.d
  { id := "2.n4", modalidad := .efecto,
    texto := "La transgresión de la buena fe contractual, así como el abuso de confianza en el desempeño del trabajo",
    supuesto := fun s => (s.transgresionBuenaFe && L.buenaFe) || (s.abusoConfianza && L.abusoConfianza),
    conducta := fun _ => true },
  -- a2.e
  { id := "2.n5", modalidad := .efecto,
    texto := "La disminución continuada y voluntaria en el rendimiento de trabajo normal o pactado",
    supuesto := fun s => s.disminucionRendimiento && L.continuada && L.rendimientoNormal,
    conducta := fun _ => true },
  -- a2.f
  { id := "2.n6", modalidad := .efecto,
    texto := "La embriaguez habitual o toxicomanía si repercuten negativamente en el trabajo",
    supuesto := fun s => s.embriaguezToxicomania && L.habitual && L.repercuten,
    conducta := fun _ => true },
  -- a2.g
  { id := "2.n7", modalidad := .efecto,
    texto := "El acoso por razón de origen racial o étnico, religión o convicciones, discapacidad, edad u orientación sexual y el acoso sexual o por razón de sexo al empresario o a las personas que trabajan en la empresa",
    supuesto := fun s => s.acoso,
    conducta := fun _ => true }
]

/-! ## Veredictos -/

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun L => conforme (normas L) s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L =>
    let ns := normas L
    ns.any fun n => n.id == id && aplica ns n s

/-! ## Casos de prueba — apartado 1 -/

/-- Despido empresarial con incumplimiento del trabajador: el permiso aplica sólo si la
lectura considera el incumplimiento «grave y culpable». -/
example : veredictoAplica "1.n1"
    { despidoEmpresarial := true, incumplimientoTrabajador := true, extincionContrato := true }
    = .interpretativo := by decide +kernel

/-- Sin despido empresarial, el permiso no aplica en ninguna lectura. -/
example : veredictoAplica "1.n1"
    { despidoEmpresarial := false, incumplimientoTrabajador := true }
    = .contradictorio := by decide +kernel

/-- Sin incumplimiento del trabajador, el permiso no aplica en ninguna lectura. -/
example : veredictoAplica "1.n1"
    { despidoEmpresarial := true, incumplimientoTrabajador := false }
    = .contradictorio := by decide +kernel

/-- El permiso nunca infringe; la situación es conforme en toda lectura. -/
example : veredictoConforme
    { despidoEmpresarial := true, extincionContrato := true }
    = .robusto := by decide +kernel

/-! ## Casos de prueba — apartado 2 -/

/-- Faltas de asistencia/puntualidad: el efecto «incumplimiento contractual» depende de
si la lectura exige que sean «repetidas» e «injustificadas». -/
example : veredictoEfecto "2.n1"
    { faltasAsistenciaOPuntualidad := true }
    = .interpretativo := by decide +kernel

/-- Sin faltas, no hay efecto en ninguna lectura. -/
example : veredictoEfecto "2.n1"
    { faltasAsistenciaOPuntualidad := false }
    = .contradictorio := by decide +kernel

/-- Acoso: el efecto se produce en toda lectura (no hay término abierto en la g). -/
example : veredictoEfecto "2.n7"
    { acoso := true }
    = .robusto := by decide +kernel

/-- Transgresión de la buena fe: el efecto depende de si la lectura califica la
transgresión como «buena fe contractual». -/
example : veredictoEfecto "2.n4"
    { transgresionBuenaFe := true }
    = .interpretativo := by decide +kernel

/-- Embriaguez/toxicomanía: el efecto depende de «habitual» y de que «repercuten
negativamente». -/
example : veredictoEfecto "2.n6"
    { embriaguezToxicomania := true }
    = .interpretativo := by decide +kernel

end ET.A54
