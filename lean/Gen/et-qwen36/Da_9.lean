import LexBOE
/-!
# ET Disposición adicional trigésima — Transición a otras formas de empleo en el sector público

Modelado:
* Una única regla de efecto: las previsiones del art. 21 bis (transición a otras formas
  de empleo) se aplican al personal empleado público.
* Los términos abiertos («en los términos dispuestos por su normativa específica»,
  «en especial, por lo dispuesto por la normativa en materia de incompatibilidades…»)
  son remisiones a otras normas; se cuantifican sobre ellos y nunca se resuelven.
* Referencias (no formalizadas): ET art. 21 bis; normativa de incompatibilidades del
  personal empleado público; normativa reguladora del ejercicio del alto cargo.
-/

namespace ET.Da_9
open LexBOE

/-- Hechos de una situación de transición a otras formas de empleo. -/
structure Caso where
  esPersonalEmpleadoPublico : Bool := false
  transicionOtrasFormas : Bool := false
  deriving Repr

/-- Términos abiertos: remisiones a normativa específica. -/
structure Lectura where
  /-- «en los términos dispuestos por su normativa específica»: ¿la normativa específica
  del personal empleado público dispone los términos de la aplicación? -/
  normativaEspecificaDispone : Bool
  /-- «en especial, por lo dispuesto por la normativa en materia de incompatibilidades del
  personal empleado público y la reguladora del ejercicio del alto cargo»: ¿esa normativa
  rige la aplicación? -/
  incompatibilidadesRegulan : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

-- ref: ET art. 21 bis
-- ref: normativa de incompatibilidades del personal empleado público
-- ref: normativa reguladora del ejercicio del alto cargo

def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .efecto, destinatario := "el personal empleado público",
    texto := "serán de aplicación al personal empleado público",
    supuesto := fun s => s.esPersonalEmpleadoPublico && s.transicionOtrasFormas
        && L.normativaEspecificaDispone && L.incompatibilidadesRegulan,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Personal empleado público en situación de transición: la aplicación se produce sólo si
las normas remitidas disponen los términos; depende de la lectura. -/
example : veredictoEfecto "0.n1"
    { esPersonalEmpleadoPublico := true, transicionOtrasFormas := true }
    = .interpretativo := by decide +kernel

/-- No es personal empleado público: la aplicación no se produce en ninguna lectura. -/
example : veredictoEfecto "0.n1"
    { esPersonalEmpleadoPublico := false, transicionOtrasFormas := true }
    = .contradictorio := by decide +kernel

/-- No hay norma infringible (sólo un efecto): la situación es conforme en toda lectura. -/
example : veredictoConforme
    { esPersonalEmpleadoPublico := true, transicionOtrasFormas := true }
    = .robusto := by decide +kernel

end ET.Da_9
