import LexBOE
/-!
# ET art. 45 — Causas y efectos de la suspensión

Modelado:
* El chapeau del apartado 1 («El contrato de trabajo podrá suspenderse por las siguientes
  causas») se materializa en cada causa enumerada (a)–o)) como un permiso individual.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las duraciones de referencia («seis años», «nueve meses») se definen en días, aunque los
  límites de edad se modelan como `Bool` factuales.
-/

namespace ET.A45
open LexBOE

def mes : Nat := 30
def anio : Nat := 12 * mes

/-- Hechos de una situación de suspensión del contrato de trabajo. -/
structure Caso where
  contratoSuspendido : Bool := false
  -- a45.1.a)
  mutuoAcuerdo : Bool := false
  -- a45.1.b)
  causasConsignadasContrato : Bool := false
  -- a45.1.c)
  incapacidadTemporal : Bool := false
  -- a45.1.d)
  nacimientoAdopcionGuardaAcogimiento : Bool := false
  menorSeisAnos : Bool := false
  mayorSeisAnosDiscapacidad : Bool := false
  mayorSeisAnosCircunstancias : Bool := false  -- por circunstancias/experiencias/extranjero
  -- a45.1.e)
  riesgoEmbarazoOLactancia : Bool := false
  -- a45.1.f)
  cargoPublicoRepresentativo : Bool := false
  -- a45.1.g)
  privacionLibertad : Bool := false
  sentenciaCondenatoria : Bool := false
  -- a45.1.h)
  suspensionEmpleoSueldo : Bool := false
  -- a45.1.i)
  fuerzaMayorTemporal : Bool := false
  -- a45.1.j)
  causaJ : Bool := false  -- se invoca una causa de suspensión
  -- a45.1.k)
  excedenciaForzosa : Bool := false
  -- a45.1.l)
  huelga : Bool := false
  -- a45.1.m)
  cierreLegal : Bool := false
  -- a45.1.n)
  violenciaGeneroSexual : Bool := false
  -- a45.1.o)
  permisoParental : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a45.1.d) «tengan especiales dificultades de inserción social y familiar debidamente
  acreditadas por los servicios sociales competentes»: ¿se acreditan tales dificultades? -/
  dificultadesInsercion : Bool
  /-- a45.1.h) «por razones disciplinarias»: ¿las razones de la suspensión de empleo y sueldo
  son disciplinarias? -/
  razonesDisciplinarias : Bool
  /-- a45.1.j) «Causas económicas, técnicas, organizativas o de producción»: ¿la causa
  invocada encaja en alguna de esas categorías? -/
  causaJProcede : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- El chapeau «El contrato de trabajo podrá suspenderse por las siguientes causas:» se
  -- materializa en cada causa enumerada como permiso individual.
  { id := "1.n1", modalidad := .permiso,
    texto := "Mutuo acuerdo de las partes.",
    supuesto := fun s => s.mutuoAcuerdo, conducta := fun s => s.contratoSuspendido },
  { id := "1.n2", modalidad := .permiso,
    texto := "Las consignadas válidamente en el contrato.",
    supuesto := fun s => s.causasConsignadasContrato, conducta := fun s => s.contratoSuspendido },
  { id := "1.n3", modalidad := .permiso,
    texto := "Incapacidad temporal de los trabajadores.",
    supuesto := fun s => s.incapacidadTemporal, conducta := fun s => s.contratoSuspendido },
  -- ref: Código Civil; leyes civiles de las comunidades autónomas
  { id := "1.n4", modalidad := .permiso,
    texto := "Nacimiento, adopción, guarda con fines de adopción o acogimiento, de conformidad con el Código Civil o las leyes civiles de las comunidades autónomas que lo regulen, de menores de seis años o de menores de edad mayores de seis años con discapacidad o que por sus circunstancias y experiencias personales o por provenir del extranjero, tengan especiales dificultades de inserción social y familiar debidamente acreditadas por los servicios sociales competentes.",
    supuesto := fun s => s.nacimientoAdopcionGuardaAcogimiento &&
      (s.menorSeisAnos || s.mayorSeisAnosDiscapacidad ||
       (s.mayorSeisAnosCircunstancias && L.dificultadesInsercion)),
    conducta := fun s => s.contratoSuspendido },
  { id := "1.n5", modalidad := .permiso,
    texto := "Riesgo durante el embarazo y riesgo durante la lactancia natural de un menor de nueve meses.",
    supuesto := fun s => s.riesgoEmbarazoOLactancia, conducta := fun s => s.contratoSuspendido },
  { id := "1.n6", modalidad := .permiso,
    texto := "Ejercicio de cargo público representativo.",
    supuesto := fun s => s.cargoPublicoRepresentativo, conducta := fun s => s.contratoSuspendido },
  { id := "1.n7", modalidad := .permiso,
    texto := "Privación de libertad del trabajador, mientras no exista sentencia condenatoria.",
    supuesto := fun s => s.privacionLibertad && !s.sentenciaCondenatoria,
    conducta := fun s => s.contratoSuspendido },
  { id := "1.n8", modalidad := .permiso,
    texto := "Suspensión de empleo y sueldo, por razones disciplinarias.",
    supuesto := fun s => s.suspensionEmpleoSueldo && L.razonesDisciplinarias,
    conducta := fun s => s.contratoSuspendido },
  { id := "1.n9", modalidad := .permiso,
    texto := "Fuerza mayor temporal.",
    supuesto := fun s => s.fuerzaMayorTemporal, conducta := fun s => s.contratoSuspendido },
  { id := "1.n10", modalidad := .permiso,
    texto := "Causas económicas, técnicas, organizativas o de producción.",
    supuesto := fun s => s.causaJ && L.causaJProcede,
    conducta := fun s => s.contratoSuspendido },
  { id := "1.n11", modalidad := .permiso,
    texto := "Excedencia forzosa.",
    supuesto := fun s => s.excedenciaForzosa, conducta := fun s => s.contratoSuspendido },
  { id := "1.n12", modalidad := .permiso,
    texto := "Ejercicio del derecho de huelga.",
    supuesto := fun s => s.huelga, conducta := fun s => s.contratoSuspendido },
  { id := "1.n13", modalidad := .permiso,
    texto := "Cierre legal de la empresa.",
    supuesto := fun s => s.cierreLegal, conducta := fun s => s.contratoSuspendido },
  { id := "1.n14", modalidad := .permiso,
    texto := "Decisión de la trabajadora que se vea obligada a abandonar su puesto de trabajo como consecuencia de ser víctima de violencia de género o de violencia sexual.",
    supuesto := fun s => s.violenciaGeneroSexual, conducta := fun s => s.contratoSuspendido },
  { id := "1.n15", modalidad := .permiso,
    texto := "Disfrute del permiso parental.",
    supuesto := fun s => s.permisoParental, conducta := fun s => s.contratoSuspendido },
  { id := "2.n1", modalidad := .efecto,
    texto := "La suspensión exonera de las obligaciones recíprocas de trabajar y remunerar el trabajo.",
    supuesto := fun s => s.contratoSuspendido, conducta := fun _ => true }
]

/-! ## Veredictos -/

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

/-- Mutuo acuerdo: la causa habilita la suspensión en toda lectura. -/
example : veredictoAplica "1.n1" { mutuoAcuerdo := true } = .robusto := by decide +kernel

/-- Incapacidad temporal: causa habilitante en toda lectura. -/
example : veredictoAplica "1.n3" { incapacidadTemporal := true } = .robusto := by decide +kernel

/-- Privación de libertad sin sentencia condenatoria: habilita. -/
example : veredictoAplica "1.n7" { privacionLibertad := true, sentenciaCondenatoria := false }
    = .robusto := by decide +kernel

/-- Privación de libertad con sentencia condenatoria: no habilita («mientras no exista
sentencia condenatoria»). -/
example : veredictoAplica "1.n7" { privacionLibertad := true, sentenciaCondenatoria := true }
    = .contradictorio := by decide +kernel

/-- Menor mayor de seis años por circunstancias: depende de que las «especiales dificultades
de inserción social y familiar» estén «debidamente acreditadas». -/
example : veredictoAplica "1.n4"
    { nacimientoAdopcionGuardaAcogimiento := true, mayorSeisAnosCircunstancias := true }
    = .interpretativo := by decide +kernel

/-- Suspensión de empleo y sueldo: depende de que las razones sean «disciplinarias». -/
example : veredictoAplica "1.n8" { suspensionEmpleoSueldo := true } = .interpretativo := by decide +kernel

/-- Causa económica/técnica/organativa/producción invocada: depende de que encaje en la
categoría. -/
example : veredictoAplica "1.n10" { causaJ := true } = .interpretativo := by decide +kernel

/-- Suspensión del contrato: se exonera de las obligaciones recíprocas en toda lectura. -/
example : veredictoEfecto "2.n1" { contratoSuspendido := true } = .robusto := by decide +kernel

/-- Sin suspensión, no se produce el efecto de exoneración. -/
example : veredictoEfecto "2.n1" { contratoSuspendido := false } = .contradictorio := by decide +kernel

/-- No hay prohibiciones ni obligaciones infringibles: toda situación es conforme. -/
example : veredictoConforme { contratoSuspendido := true } = .robusto := by decide +kernel

end ET.A45
