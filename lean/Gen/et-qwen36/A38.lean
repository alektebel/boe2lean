import LexBOE
/-!
# ET art. 38 — Vacaciones anuales

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador: el ET cuenta meses
  de calendario). «treinta días naturales» = 30; «dos meses» = 2 * mes; «dieciocho meses»
  = 18 * mes.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Ref: ET art. 48.4, 48.5 y 48.7 (suspensiones del contrato) — no se formalizan, sólo se
  etiquetan como hechos (`coincidenciaSuspensionArt48`).
* Ref: convenio colectivo / contrato individual — no se formalizan.
-/

namespace ET.A38
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de vacaciones anuales. -/
structure Caso where
  -- a38.1
  hayPeriodoVacaciones : Bool := true
  duracionPactada : Nat := 30            -- días naturales pactados
  sustitucionEconomico : Bool := false   -- ¿se sustituye por compensación económica?
  -- a38.2
  acuerdoAlcanzado : Bool := true        -- «de común acuerdo» entendido como resultado
  negociacionRealizada : Bool := true    -- «de común acuerdo» entendido como medio
  respetPlanificacionConvenio : Bool := true
  desacuerdoPartes : Bool := false
  fechaFijadaJudicial : Bool := false
  -- a38.3
  calendarioFijado : Bool := true
  avisoAntelacion : Nat := 60            -- días de antelación del aviso de fechas
  coincidenciaItEmbarazo : Bool := false -- IT derivada de embarazo, parto o lactancia
  coincidenciaSuspensionArt48 : Bool := false -- ref: ET art. 48.4, 48.5, 48.7
  disfrutoFechaDistinta : Bool := false
  coincidenciaItDistintas : Bool := false
  imposibilidadTotal : Bool := false
  imposibilidadParcial : Bool := false
  disfrutoTrasFinIt : Bool := false
  diasTranscurridos : Nat := 0           -- días desde el final del año de origen
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a38.2 «se fijará de común acuerdo entre el empresario y el trabajador»: ¿el «común
  acuerdo» es un deber de resultado (debe alcanzarse el acuerdo) o un deber de medio
  (basta con negociar)? -/
  acuerdoDeResultado : Bool
  /-- a38.2 «de conformidad con lo establecido en su caso en los convenios colectivos
  sobre planificación anual de las vacaciones»: ¿vincula el convenio? -/
  convenioPlanificacionVincula : Bool
  /-- a38.3 «que imposibilite al trabajador disfrutarlas, total o parcialmente»: ¿la
  imposibilidad parcial basta para que la IT de contingencias distintas desplace el
  disfrute? -/
  imposibilidadParcialBasta : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a38.1
  { id := "1.n1", modalidad := .definicion,
    texto := "El periodo de vacaciones anuales retribuidas, no sustituible por compensación económica, será el pactado en convenio colectivo o contrato individual.",
    supuesto := fun s => s.hayPeriodoVacaciones, conducta := fun _ => true },
  { id := "1.n2", modalidad := .prohibicion,
    texto := "no sustituible por compensación económica",
    supuesto := fun s => s.hayPeriodoVacaciones, conducta := fun s => s.sustitucionEconomico },
  { id := "1.n3", modalidad := .prohibicion,
    texto := "En ningún caso la duración será inferior a treinta días naturales.",
    supuesto := fun s => s.hayPeriodoVacaciones, conducta := fun s => s.duracionPactada < 30 },
  -- a38.2
  { id := "2.n1", modalidad := .obligacion, destinatario := "el empresario y el trabajador",
    texto := "El periodo o periodos de su disfrute se fijará de común acuerdo entre el empresario y el trabajador",
    supuesto := fun s => s.hayPeriodoVacaciones,
    conducta := fun s => if L.acuerdoDeResultado then s.acuerdoAlcanzado else s.negociacionRealizada },
  { id := "2.n2", modalidad := .obligacion, destinatario := "el empresario y el trabajador",
    texto := "de conformidad con lo establecido en su caso en los convenios colectivos sobre planificación anual de las vacaciones",
    supuesto := fun s => s.hayPeriodoVacaciones && L.convenioPlanificacionVincula,
    conducta := fun s => s.respetPlanificacionConvenio },
  { id := "2.n3", modalidad := .obligacion, destinatario := "la jurisdicción social",
    texto := "la jurisdicción social fijará la fecha que para el disfrute corresponda",
    supuesto := fun s => s.desacuerdoPartes, conducta := fun s => s.fechaFijadaJudicial },
  { id := "2.n4", modalidad := .efecto,
    texto := "su decisión será irrecurrible",
    supuesto := fun s => s.desacuerdoPartes && s.fechaFijadaJudicial, conducta := fun _ => true },
  { id := "2.n5", modalidad := .efecto,
    texto := "El procedimiento será sumario y preferente.",
    supuesto := fun s => s.desacuerdoPartes && s.fechaFijadaJudicial, conducta := fun _ => true },
  -- a38.3
  { id := "3.n1", modalidad := .obligacion, destinatario := "en cada empresa",
    texto := "El calendario de vacaciones se fijará en cada empresa.",
    supuesto := fun s => s.hayPeriodoVacaciones, conducta := fun s => s.calendarioFijado },
  -- el sujeto literal del texto es «El trabajador»; quien debe informar es la empresa
  { id := "3.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "El trabajador conocerá las fechas que le correspondan dos meses antes, al menos, del comienzo del disfrute.",
    supuesto := fun s => s.hayPeriodoVacaciones && s.calendarioFijado,
    conducta := fun s => s.avisoAntelacion >= 2 * mes },
  { id := "3.n3", modalidad := .derecho,
    texto := "se tendrá derecho a disfrutar las vacaciones en fecha distinta a la de la incapacidad temporal o a la del disfrute del permiso que por aplicación de dicho precepto le correspondiera, al finalizar el periodo de suspensión, aunque haya terminado el año natural a que correspondan.",
    supuesto := fun s => s.hayPeriodoVacaciones &&
      (s.coincidenciaItEmbarazo || s.coincidenciaSuspensionArt48),
    conducta := fun s => s.disfrutoFechaDistinta },
  -- el límite de los dieciocho meses se modela como condición del permiso (los permisos
  -- nunca infringen); «total o parcialmente» es el término abierto.
  { id := "3.n4", modalidad := .permiso, destinatario := "el trabajador",
    texto := "el trabajador podrá hacerlo una vez finalice su incapacidad y siempre que no hayan transcurrido más de dieciocho meses a partir del final del año en que se hayan originado.",
    supuesto := fun s => s.hayPeriodoVacaciones && s.coincidenciaItDistintas
        && (s.imposibilidadTotal || (L.imposibilidadParcialBasta && s.imposibilidadParcial))
        && s.diasTranscurridos <= 18 * mes,
    conducta := fun s => s.disfrutoTrasFinIt }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- 25 días pactados: por debajo del mínimo de treinta, infracción en toda lectura. -/
example : veredictoConforme { duracionPactada := 25 } = .contradictorio := by decide +kernel

/-- Sustituir las vacaciones por compensación económica: prohibido en toda lectura. -/
example : veredictoConforme { sustitucionEconomico := true } = .contradictorio := by decide +kernel

/-- Treinta días exactos: conforme en toda lectura. -/
example : veredictoConforme { duracionPactada := 30 } = .robusto := by decide +kernel

/-- Desacuerdo sin que la jurisdicción social haya fijado fecha: incumple 2.n3 siempre. -/
example : veredictoConforme { desacuerdoPartes := true } = .contradictorio := by decide +kernel

/-- Negociación sin acuerdo alcanzado: infracción sólo si el «común acuerdo» es un deber
de resultado. -/
example : veredictoConforme
    { acuerdoAlcanzado := false, negociacionRealizada := true } = .interpretativo := by decide +kernel

/-- Fijada la fecha judicial, la decisión es irrecurrible en toda lectura. -/
example : veredictoEfecto "2.n4"
    { desacuerdoPartes := true, fechaFijadaJudicial := true } = .robusto := by decide +kernel

/-- …y el procedimiento es sumario y preferente en toda lectura. -/
example : veredictoEfecto "2.n5"
    { desacuerdoPartes := true, fechaFijadaJudicial := true } = .robusto := by decide +kernel

/-- Aviso con un mes de antelación: incumple 3.n2 en toda lectura. -/
example : veredictoConforme { avisoAntelacion := 30 } = .contradictorio := by decide +kernel

/-- Empresa sin calendario de vacaciones: incumple 3.n1 en toda lectura. -/
example : veredictoConforme { calendarioFijado := false } = .contradictorio := by decide +kernel

/-- Coincidencia con IT de embarazo y disfrute en la misma fecha: lesiona el derecho en
toda lectura. -/
example : veredictoConforme { coincidenciaItEmbarazo := true } = .contradictorio := by decide +kernel

/-- …y disfrutando en fecha distinta, conforme en toda lectura. -/
example : veredictoConforme
    { coincidenciaItEmbarazo := true, disfrutoFechaDistinta := true } = .robusto := by decide +kernel

/-- Coincidencia con suspensión del contrato (ref: ET art. 48.4, 48.5, 48.7): mismo
resultado. -/
example : veredictoConforme
    { coincidenciaSuspensionArt48 := true, disfrutoFechaDistinta := true } = .robusto := by decide +kernel

end ET.A38
