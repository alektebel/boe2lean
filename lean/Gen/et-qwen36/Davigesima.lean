import LexBOE
/-!
# ET disposición adicional vigésima — Contratos formativos celebrados con trabajadores con discapacidad

Modelado:
* El texto no contiene términos abiertos («causas justificadas», «razonable», remisiones a
  convenio…): `Lectura := Unit` y todos los veredictos son robustos o contradictorios.
* El apartado 2 remite al art. 7 del RD 1368/1985: el contenido de esas peculiaridades es
  una norma externa y no se formaliza; sólo se registra el efecto de que «continúan siendo
  de aplicación».
* «durante la vigencia del contrato» acota temporalmente la bonificación del apartado 1;
  no se modela como hecho independiente.
* La bonificación es un porcentaje (50 % de la cuota de contingencias comunes), no una
  cantidad liquidada: no se modelan céntimos.
-/

namespace ET.Davigesima
open LexBOE

/-- Hechos de una situación de bonificación de contratos formativos. -/
structure Caso where
  contratoFormativo : Bool := false
  trabajadorConDiscapacidad : Bool := false
  centroEspecialEmpleo : Bool := false
  bonificacionAplicada : Bool := false     -- la bonificación del 50 % llega a aplicarse
  tgssAplicaBonificacion : Bool := false   -- la TGSS la aplica con sus datos y programas
  inspeccionVigila : Bool := false         -- la Inspección vigila su procedencia
  peculiaridadesAplicadas : Bool := false  -- peculiaridades del RD 1368/1985, art. 7
  deriving Repr

abbrev Lectura := Unit

/-- Bonificaciones «a las que se refiere el apartado 1» (y por tanto las del apartado 3). -/
def bonificacionProcedente (s : Caso) : Bool :=
  s.contratoFormativo && s.trabajadorConDiscapacidad

def normas (_L : Lectura) : Normas Caso := [
  -- Apartado 1. ref: ET art. 11 (contratos formativos)
  { id := "1.n1", modalidad := .derecho, destinatario := "Las empresas",
    texto := "tendrán derecho a una bonificación de cuotas con cargo a los presupuestos del Servicio Público de Empleo Estatal, durante la vigencia del contrato, del cincuenta por ciento de la cuota empresarial de la Seguridad Social correspondiente a contingencias comunes, previstas para estos contratos",
    supuesto := bonificacionProcedente,
    conducta := fun s => s.bonificacionAplicada },
  -- Apartado 2. ref: RD 1368/1985, art. 7 (norma externa; su contenido no se formaliza)
  { id := "2.n1", modalidad := .efecto,
    texto := "Continuarán siendo de aplicación a los contratos formativos que se celebren con trabajadores con discapacidad que trabajen en centros especiales de empleo las peculiaridades que para dichos contratos se prevén en el artículo 7 del Real Decreto 1368/1985",
    supuesto := fun s => bonificacionProcedente s && s.centroEspecialEmpleo,
    conducta := fun s => s.peculiaridadesAplicadas },
  -- Apartado 3
  { id := "3.n1", modalidad := .obligacion, destinatario := "la Tesorería General de la Seguridad Social",
    texto := "se aplicarán por la Tesorería General de la Seguridad Social conforme a los datos, aplicaciones y programas de los que disponga para la gestión liquidatoria y recaudatoria de recursos del sistema de la Seguridad Social",
    supuesto := bonificacionProcedente,
    conducta := fun s => s.tgssAplicaBonificacion },
  { id := "3.n2", modalidad := .obligacion, destinatario := "La Inspección de Trabajo y Seguridad Social",
    texto := "La Inspección de Trabajo y Seguridad Social vigilará su procedencia",
    supuesto := bonificacionProcedente,
    conducta := fun s => s.inspeccionVigila }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Apartado 1: contrato formativo con discapacidad y bonificación aplicada: conforme. -/
example : veredictoConforme
    { contratoFormativo := true, trabajadorConDiscapacidad := true, bonificacionAplicada := true,
      tgssAplicaBonificacion := true, inspeccionVigila := true }
    = .robusto := by decide +kernel

/-- Apartado 1: sin aplicar la bonificación se incumple el derecho (y las obligaciones del
apartado 3): infracción en toda lectura. -/
example : veredictoConforme
    { contratoFormativo := true, trabajadorConDiscapacidad := true }
    = .contradictorio := by decide +kernel

/-- Apartado 1: contrato formativo sin trabajador con discapacidad: no hay derecho. -/
example : veredictoConforme { contratoFormativo := true } = .robusto := by decide +kernel

/-- Apartado 2: en centro especial de empleo, las peculiaridades «continúan siendo de
aplicación»: se produce el efecto. -/
example : veredictoEfecto "2.n1"
    { contratoFormativo := true, trabajadorConDiscapacidad := true, centroEspecialEmpleo := true,
      peculiaridadesAplicadas := true }
    = .robusto := by decide +kernel

/-- Apartado 2: sin aplicar las peculiaridades, el efecto no se produce. -/
example : veredictoEfecto "2.n1"
    { contratoFormativo := true, trabajadorConDiscapacidad := true, centroEspecialEmpleo := true }
    = .contradictorio := by decide +kernel

/-- Apartado 2: fuera de centro especial de empleo, el efecto no se produce. -/
example : veredictoEfecto "2.n1"
    { contratoFormativo := true, trabajadorConDiscapacidad := true, peculiaridadesAplicadas := true }
    = .contradictorio := by decide +kernel

/-- Apartado 3: la TGSS aplica la bonificación y la Inspección vigila: conforme. -/
example : veredictoConforme
    { contratoFormativo := true, trabajadorConDiscapacidad := true, bonificacionAplicada := true,
      tgssAplicaBonificacion := true, inspeccionVigila := true }
    = .robusto := by decide +kernel

/-- Apartado 3: la TGSS no aplica la bonificación: incumple su obligación. -/
example : veredictoConforme
    { contratoFormativo := true, trabajadorConDiscapacidad := true, bonificacionAplicada := true,
      inspeccionVigila := true }
    = .contradictorio := by decide +kernel

/-- Apartado 3: la Inspección no vigila: incumple su obligación. -/
example : veredictoConforme
    { contratoFormativo := true, trabajadorConDiscapacidad := true, bonificacionAplicada := true,
      tgssAplicaBonificacion := true }
    = .contradictorio := by decide +kernel

end ET.Davigesima
