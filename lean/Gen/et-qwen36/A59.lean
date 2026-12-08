import LexBOE
/-!
# ET art. 59 — Prescripción y caducidad

Modelado:
* Duraciones en días; «año» = 365 días (aproximación del formalizador: el ET cuenta
  años de calendario).
* La prescripción y la caducidad se modelan como `efecto`: se produce el efecto
  «prescrito/caducado» cuando el plazo correspondiente ha transcurrido.
* La interrupción de la caducidad por conciliación se aproxima como bloqueo de la
  caducidad (no se modela el reinicio del cómputo).
* «Días hábiles» no se modela: los días son `Nat` sin distinguir hábiles/inhábiles.
-/

namespace ET.A59
open LexBOE

def anio : Nat := 365

/-- Hechos de una situación de prescripción o caducidad. -/
structure Caso where
  -- a1
  esAccionGeneral : Bool := false
  plazoEspecialSenalado : Bool := false
  diasDesdeTerminacion : Nat := 0
  finPorVencimiento : Bool := false
  serviciosContinuadosConProrrroga : Bool := false
  -- a2
  esAccionPercepciones : Bool := false
  diasDesdeEjercicioPosible : Nat := 0
  -- a3
  esAccionIgualdadRetributiva : Bool := false
  diasDesdeCeseDiscriminatorio : Nat := 0
  -- a4
  esAccionDespidoOTemporal : Bool := false
  diasDesdeProduccion : Nat := 0
  solicitudConciliacion : Bool := false
  -- a5
  esAccionMovilidadOMSCT : Bool := false
  diasDesdeNotificacion : Nat := 0
  hayPeriodoConsultas : Bool := false
  diasDesdeFinConsultas : Nat := 0
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a5 «tras la finalización, en su caso, del periodo de consultas»: ¿el plazo de veinte
  días se computa sólo después de finalizar el periodo de consultas (true) o desde la
  notificación aunque exista periodo de consultas (false)? -/
  computaTrasConsultas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .efecto,
    texto := "Las acciones derivadas del contrato de trabajo que no tengan señalado plazo especial prescribirán al año de su terminación",
    supuesto := fun s => (s.esAccionGeneral || s.esAccionPercepciones) && !s.plazoEspecialSenalado,
    conducta := fun s =>
      let dias := if s.esAccionPercepciones then s.diasDesdeEjercicioPosible else s.diasDesdeTerminacion
      dias > anio },
  { id := "1.n2", modalidad := .definicion,
    texto := "se considerará terminado el contrato",
    supuesto := fun s => s.finPorVencimiento || s.serviciosContinuadosConProrrroga,
    conducta := fun _ => true },
  -- a2
  { id := "2.n1", modalidad := .definicion,
    texto := "el plazo de un año se computará desde el día en que la acción pudiera ejercitarse",
    supuesto := fun s => s.esAccionPercepciones,
    conducta := fun _ => true },
  -- a3
  { id := "3.n1", modalidad := .efecto,
    texto := "prescribirán a los tres años contados desde el momento en que cese la situación discriminatoria",
    supuesto := fun s => s.esAccionIgualdadRetributiva,
    conducta := fun s => s.diasDesdeCeseDiscriminatorio > 3 * anio },
  -- a4
  { id := "4.n1", modalidad := .efecto,
    texto := "caducará a los veinte días siguientes de aquel en que se hubiera producido",
    supuesto := fun s => s.esAccionDespidoOTemporal,
    conducta := fun s => s.diasDesdeProduccion > 20 && !s.solicitudConciliacion },
  -- NO FORMALIZADO: «Los días serán hábiles» — los días del modelo son `Nat` sin
  -- distinguir hábiles de inhábiles.
  { id := "4.n2", modalidad := .definicion,
    texto := "Los días serán hábiles y el plazo de caducidad a todos los efectos",
    supuesto := fun s => s.esAccionDespidoOTemporal,
    conducta := fun _ => true },
  { id := "4.n3", modalidad := .efecto,
    texto := "El plazo de caducidad quedará interrumpido por la presentación de la solicitud de conciliación ante el órgano público de mediación, arbitraje y conciliación competente",
    supuesto := fun s => s.esAccionDespidoOTemporal && s.solicitudConciliacion,
    conducta := fun _ => true },
  -- a5
  { id := "5.n1", modalidad := .efecto,
    texto := "Lo previsto en el apartado anterior será de aplicación a las acciones contra las decisiones empresariales en materia de movilidad geográfica y modificación sustancial de condiciones de trabajo",
    supuesto := fun s => s.esAccionMovilidadOMSCT,
    conducta := fun s =>
      let dias := if L.computaTrasConsultas && s.hayPeriodoConsultas
                  then s.diasDesdeFinConsultas else s.diasDesdeNotificacion
      dias > 20 },
  { id := "5.n2", modalidad := .definicion,
    texto := "El plazo se computará desde el día siguiente a la fecha de notificación de la decisión empresarial, tras la finalización, en su caso, del periodo de consultas",
    supuesto := fun s => s.esAccionMovilidadOMSCT,
    conducta := fun _ => true }
]

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- a1
example : veredictoEfecto "1.n1" { esAccionGeneral := true, diasDesdeTerminacion := 400 } = .robusto := by decide +kernel
example : veredictoEfecto "1.n1" { esAccionGeneral := true, diasDesdeTerminacion := 300 } = .contradictorio := by decide +kernel
example : veredictoEfecto "1.n1" { esAccionGeneral := true, plazoEspecialSenalado := true, diasDesdeTerminacion := 400 } = .contradictorio := by decide +kernel

-- a2
example : veredictoEfecto "1.n1" { esAccionPercepciones := true, diasDesdeEjercicioPosible := 400 } = .robusto := by decide +kernel
example : veredictoEfecto "1.n1" { esAccionPercepciones := true, diasDesdeEjercicioPosible := 10, diasDesdeTerminacion := 400 } = .contradictorio := by decide +kernel
example : veredictoEfecto "1.n1" { esAccionPercepciones := true, diasDesdeEjercicioPosible := 366 } = .robusto := by decide +kernel

-- a3
example : veredictoEfecto "3.n1" { esAccionIgualdadRetributiva := true, diasDesdeCeseDiscriminatorio := 1100 } = .robusto := by decide +kernel
example : veredictoEfecto "3.n1" { esAccionIgualdadRetributiva := true, diasDesdeCeseDiscriminatorio := 1000 } = .contradictorio := by decide +kernel
example : veredictoEfecto "3.n1" { esAccionIgualdadRetributiva := true, diasDesdeCeseDiscriminatorio := 1096 } = .robusto := by decide +kernel

-- a4
example : veredictoEfecto "4.n1" { esAccionDespidoOTemporal := true, diasDesdeProduccion := 25 } = .robusto := by decide +kernel
example : veredictoEfecto "4.n1" { esAccionDespidoOTemporal := true, diasDesdeProduccion := 15 } = .contradictorio := by decide +kernel
example : veredictoEfecto "4.n1" { esAccionDespidoOTemporal := true, diasDesdeProduccion := 25, solicitudConciliacion := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "4.n3" { esAccionDespidoOTemporal := true, solicitudConciliacion := true } = .robusto := by decide +kernel

-- a5
example : veredictoEfecto "5.n1" { esAccionMovilidadOMSCT := true, diasDesdeNotificacion := 25 } = .robusto := by decide +kernel
example : veredictoEfecto "5.n1" { esAccionMovilidadOMSCT := true, diasDesdeNotificacion := 15 } = .contradictorio := by decide +kernel
example : veredictoEfecto "5.n1" { esAccionMovilidadOMSCT := true, hayPeriodoConsultas := true, diasDesdeNotificacion := 25, diasDesdeFinConsultas := 5 } = .interpretativo := by decide +kernel

end ET.A59
