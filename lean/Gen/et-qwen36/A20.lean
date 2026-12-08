import LexBOE
/-!
# ET art. 20 — Dirección y control de la actividad laboral

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Algunos términos abiertos describen el *contenido* del deber (qué exige la buena fe,
  qué medidas son «más oportunas», qué consideración «devida») y no una condición de
  hecho: se documentan en `Lectura` pero no intervienen en el supuesto ni en la conducta
  de las normas, porque su papel es hermenéutico, no decisorio.
* «en su defecto, por los usos y costumbres» (a2) es una norma subsidiaria sobre la fuente
  del estándar; se incorpora al `texto` de 2.n1, pero su contenido no se resuelve en Bool.
-/

namespace ET.A20
open LexBOE

/-- Hechos de una situación de dirección y control. -/
structure Caso where
  -- a1
  trabajoConvenido : Bool := true
  bajoDireccion : Bool := true
  -- a2
  hayObligacionTrabajar : Bool := true
  diligenciaColaboracion : Bool := true
  prestacionesReciprocas : Bool := true
  buenaFeCumplida : Bool := true
  -- a3
  medidasAdoptadas : Bool := false
  guardaConsideracion : Bool := true
  trabajadoresDiscapacidad : Bool := false
  tieneEnCuentaCapacidad : Bool := true
  -- a4
  faltasAlegadas : Bool := false
  reconocimientoMedico : Bool := false
  negativaTrabajador : Bool := false
  suspensionDerechos : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «en el ejercicio regular de sus facultades de dirección» -/
  ejercicioRegular : Bool
  /-- a2 «los usos y costumbres» -/
  usosCostumbres : Bool
  /-- a2 «las exigencias de la buena fe» -/
  buenaFe : Bool
  /-- a3 «las medidas que estime más oportunas» -/
  medidasOportunas : Bool
  /-- a3 «la consideración debida a su dignidad» -/
  consideracionDignidad : Bool
  /-- a3 «la capacidad real» -/
  capacidadReal : Bool
  /-- a4 «los derechos económicos que pudieran existir a cargo del empresario» -/
  derechosEconomicos : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].flatMap fun f =>
        [true, false].map fun g => ⟨a, b, c, d, e, f, g⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .obligacion, destinatario := "El trabajador",
    texto := "El trabajador estará obligado a realizar el trabajo convenido bajo la dirección del empresario o persona en quien este delegue",
    supuesto := fun s => s.trabajoConvenido, conducta := fun s => s.bajoDireccion },
  { id := "2.n1", modalidad := .obligacion, destinatario := "el trabajador",
    texto := "el trabajador debe al empresario la diligencia y la colaboración en el trabajo que marquen las disposiciones legales, los convenios colectivos y las órdenes o instrucciones adoptadas por aquel en el ejercicio regular de sus facultades de dirección y, en su defecto, por los usos y costumbres",
    supuesto := fun s => s.hayObligacionTrabajar, conducta := fun s => s.diligenciaColaboracion },
  { id := "2.n2", modalidad := .obligacion, destinatario := "el trabajador y el empresario",
    texto := "el trabajador y el empresario se someterán en sus prestaciones recíprocas a las exigencias de la buena fe",
    supuesto := fun s => s.prestacionesReciprocas, conducta := fun s => s.buenaFeCumplida },
  { id := "3.n1", modalidad := .permiso, destinatario := "El empresario",
    texto := "El empresario podrá adoptar las medidas que estime más oportunas de vigilancia y control para verificar el cumplimiento por el trabajador de sus obligaciones y deberes laborales",
    supuesto := fun s => s.medidasAdoptadas, conducta := fun s => L.medidasOportunas },
  { id := "3.n2", modalidad := .obligacion, destinatario := "El empresario",
    texto := "guardando en su adopción y aplicación la consideración debida a su dignidad",
    supuesto := fun s => s.medidasAdoptadas, conducta := fun s => s.guardaConsideracion },
  { id := "3.n3", modalidad := .obligacion, destinatario := "El empresario",
    texto := "teniendo en cuenta, en su caso, la capacidad real de los trabajadores con discapacidad",
    supuesto := fun s => s.trabajadoresDiscapacidad, conducta := fun s => s.tieneEnCuentaCapacidad },
  { id := "4.n1", modalidad := .permiso, destinatario := "El empresario",
    texto := "El empresario podrá verificar el estado de salud del trabajador que sea alegado por este para justificar sus faltas de asistencia al trabajo, mediante reconocimiento a cargo de personal médico",
    supuesto := fun s => s.faltasAlegadas, conducta := fun s => s.reconocimientoMedico },
  -- «podrá determinar» es discrecional; se modela como efecto según la extracción previa.
  { id := "4.n2", modalidad := .efecto,
    texto := "La negativa del trabajador a dichos reconocimientos podrá determinar la suspensión de los derechos económicos que pudieran existir a cargo del empresario por dichas situaciones",
    supuesto := fun s => s.negativaTrabajador && L.derechosEconomicos, conducta := fun s => s.suspensionDerechos }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- a1: el trabajador realiza el trabajo convenido bajo dirección: conforme. -/
example : veredictoConforme { trabajoConvenido := true, bajoDireccion := true } = .robusto := by decide +kernel

/-- a1: el trabajador no realiza el trabajo bajo dirección: infracción en toda lectura. -/
example : veredictoConforme { trabajoConvenido := true, bajoDireccion := false } = .contradictorio := by decide +kernel

/-- a1: sin trabajo convenido (y sin obligación de trabajar ni prestaciones recíprocas),
la norma no aplica: conforme. -/
example : veredictoConforme
    { trabajoConvenido := false, hayObligacionTrabajar := false, prestacionesReciprocas := false }
    = .robusto := by decide +kernel

/-- a2: el trabajador aporta diligencia y colaboración: conforme. -/
example : veredictoConforme { diligenciaColaboracion := true } = .robusto := by decide +kernel

/-- a2: el trabajador no aporta diligencia: infracción. -/
example : veredictoConforme { diligenciaColaboracion := false } = .contradictorio := by decide +kernel

/-- a2: incumplimiento de la buena fe: infracción. -/
example : veredictoConforme { buenaFeCumplida := false } = .contradictorio := by decide +kernel

/-- a3: el empresario adopta medidas y guarda la dignidad: conforme. -/
example : veredictoConforme { medidasAdoptadas := true, guardaConsideracion := true } = .robusto := by decide +kernel

/-- a3: el empresario no guarda la consideración debida a la dignidad: infracción. -/
example : veredictoConforme { medidasAdoptadas := true, guardaConsideracion := false } = .contradictorio := by decide +kernel

/-- a3: con trabajadores con discapacidad, se tiene en cuenta su capacidad: conforme. -/
example : veredictoConforme { trabajadoresDiscapacidad := true, tieneEnCuentaCapacidad := true } = .robusto := by decide +kernel

/-- a4: negativa del trabajador y suspensión de derechos: el efecto se produce sólo si
«existen derechos económicos» a cargo del empresario, según la lectura. -/
example : veredictoEfecto "4.n2" { negativaTrabajador := true, suspensionDerechos := true } = .interpretativo := by decide +kernel

/-- a4: sin negativa del trabajador, no se produce el efecto en ninguna lectura. -/
example : veredictoEfecto "4.n2" { negativaTrabajador := false } = .contradictorio := by decide +kernel

/-- a4: negativa pero sin suspensión de derechos: el efecto no se produce. -/
example : veredictoEfecto "4.n2" { negativaTrabajador := true, suspensionDerechos := false } = .contradictorio := by decide +kernel

end ET.A20
