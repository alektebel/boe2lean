import LexBOE
/-!
# ET art. 32 — Garantías del salario

Modelado:
* Duraciones en días; «un año» = 365 días (aproximación del formalizador).
* Dinero en céntimos; el SMI se fija en una cantidad de referencia (aproximación).
* Las remisiones a otras normas («con arreglo a la ley», «mínimo legal») no se resuelven:
  se cuantifican con `Lectura` o se comentan.
-/

namespace ET.A32
open LexBOE

def anio : Nat := 365
/-- SMI mensual de referencia, en céntimos (aproximación del formalizador). -/
def smi : Nat := 113400

/-- Hechos de una situación de garantías salariales. -/
structure Caso where
  -- a32.1
  creditoSalarial : Bool := false
  ultimosTreintaDias : Bool := false
  cuantiaCredito : Nat := 0            -- céntimos
  garantizadoPrendaHipoteca : Bool := false
  -- a32.2
  objetosElaborados : Bool := false
  enPosesionOPropiedadEmpresario : Bool := false
  -- a32.3
  protegidoAp1 : Bool := false
  protegidoAp2 : Bool := false
  protegidoParcialmente : Bool := false
  diasSalarioPendiente : Nat := 0
  hayCreditoDerechoReal : Bool := false
  indemnizacionDespido : Bool := false
  baseIndemnizacion : Nat := 0         -- céntimos
  -- a32.4
  diasDesdeExigibilidad : Nat := 0
  -- a32.5
  concurso : Bool := false
  concurrenOtrosCreditos : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a32.3 «en los supuestos en los que estos, con arreglo a la ley, sean preferentes»:
  ¿la ley confiere preferencia a los créditos con derecho real? -/
  derechoRealPreferentePorLey : Bool
  /-- a32.3 «Los créditos por salarios no protegidos en los apartados anteriores»: ¿un crédito
  sólo parcialmente protegido por los apartados 1 y 2 se considera protegido? -/
  proteccionParcialCubre : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

/-- Cuantía singularmente privilegiada del a32.3. -/
def cuantiaPrivilegio (s : Caso) : Nat := 3 * smi * s.diasSalarioPendiente

def normas (L : Lectura) : Normas Caso := [
  -- a32.1
  { id := "1.n1", modalidad := .efecto,
    texto := "gozarán de preferencia sobre cualquier otro crédito",
    supuesto := fun s => s.creditoSalarial && s.ultimosTreintaDias && s.cuantiaCredito ≤ 2 * smi,
    conducta := fun _ => true },
  -- a32.2
  { id := "2.n1", modalidad := .efecto,
    texto := "Los créditos salariales gozarán de preferencia sobre cualquier otro crédito",
    supuesto := fun s => s.creditoSalarial && s.objetosElaborados && s.enPosesionOPropiedadEmpresario,
    conducta := fun _ => true },
  -- a32.3
  { id := "3.n1", modalidad := .definicion,
    texto := "tendrán la condición de singularmente privilegiados en la cuantía que resulte de multiplicar el triple del salario mínimo interprofesional por el número de días del salario pendientes de pago",
    supuesto := fun s => s.creditoSalarial && !s.protegidoAp1 && !s.protegidoAp2 && !(s.protegidoParcialmente && L.proteccionParcialCubre),
    conducta := fun s => s.cuantiaCredito ≤ cuantiaPrivilegio s },
  { id := "3.n2", modalidad := .efecto,
    texto := "gozando de preferencia sobre cualquier otro crédito",
    supuesto := fun s => s.creditoSalarial && !s.protegidoAp1 && !s.protegidoAp2 && !(s.protegidoParcialmente && L.proteccionParcialCubre) && s.diasSalarioPendiente > 0,
    conducta := fun _ => true },
  -- ref: «con arreglo a la ley» (p. ej. art. 280 LC); la ley no se formaliza.
  -- Esta norma excepciona a 3.n2: lleva `excepcionDe` apuntando a la norma que excepciona.
  { id := "3.n3", modalidad := .efecto, excepcionDe := ["3.n2"],
    texto := "excepto los créditos con derecho real, en los supuestos en los que estos, con arreglo a la ley, sean preferentes",
    supuesto := fun s => s.hayCreditoDerechoReal && L.derechoRealPreferentePorLey,
    conducta := fun _ => true },
  -- ref: «mínimo legal» de la indemnización (ET art. 97); no se formaliza.
  { id := "3.n4", modalidad := .efecto,
    texto := "La misma consideración tendrán las indemnizaciones por despido en la cuantía correspondiente al mínimo legal calculada sobre una base que no supere el triple del salario mínimo",
    supuesto := fun s => s.indemnizacionDespido && s.baseIndemnizacion ≤ 3 * smi,
    conducta := fun _ => true },
  -- a32.4
  { id := "4.n1", modalidad := .definicion,
    texto := "El plazo para ejercitar los derechos de preferencia del crédito salarial es de un año, a contar desde el momento en que debió percibirse el salario",
    supuesto := fun s => s.creditoSalarial,
    conducta := fun s => s.diasDesdeExigibilidad ≤ anio },
  { id := "4.n2", modalidad := .efecto,
    texto := "transcurrido el cual prescribirán tales derechos",
    supuesto := fun s => s.creditoSalarial && s.diasDesdeExigibilidad > anio,
    conducta := fun _ => true },
  -- a32.5
  { id := "5.n1", modalidad := .efecto,
    texto := "Las preferencias reconocidas en los apartados precedentes serán de aplicación",
    supuesto := fun s => !s.concurso && s.concurrenOtrosCreditos,
    conducta := fun _ => true },
  -- ref: Ley 22/2003, de 9 de julio, Concursal; no se formaliza.
  { id := "5.n2", modalidad := .efecto,
    texto := "serán de aplicación las disposiciones de la Ley 22/2003, de 9 de julio, Concursal, relativas a la clasificación de los créditos y a las ejecuciones y apremios",
    supuesto := fun s => s.concurso,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- a32.1
example : veredictoEfecto "1.n1" { creditoSalarial := true, ultimosTreintaDias := true, cuantiaCredito := 2 * smi } = .robusto := by decide +kernel
example : veredictoEfecto "1.n1" { creditoSalarial := true, ultimosTreintaDias := true, cuantiaCredito := 2 * smi + 1 } = .contradictorio := by decide +kernel
example : veredictoEfecto "1.n1" { creditoSalarial := true, ultimosTreintaDias := true, cuantiaCredito := smi, garantizadoPrendaHipoteca := true } = .robusto := by decide +kernel

-- a32.2
example : veredictoEfecto "2.n1" { creditoSalarial := true, objetosElaborados := true, enPosesionOPropiedadEmpresario := true } = .robusto := by decide +kernel
example : veredictoEfecto "2.n1" { creditoSalarial := true, objetosElaborados := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "2.n1" { objetosElaborados := true, enPosesionOPropiedadEmpresario := true } = .contradictorio := by decide +kernel

-- a32.3
example : veredictoEfecto "3.n2" { creditoSalarial := true, diasSalarioPendiente := 5 } = .robusto := by decide +kernel
example : veredictoEfecto "3.n2" { creditoSalarial := true, diasSalarioPendiente := 5, hayCreditoDerechoReal := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "3.n2" { creditoSalarial := true, protegidoAp1 := true, diasSalarioPendiente := 5 } = .contradictorio := by decide +kernel
example : veredictoEfecto "3.n2" { creditoSalarial := true, protegidoParcialmente := true, diasSalarioPendiente := 5 } = .interpretativo := by decide +kernel
example : veredictoEfecto "3.n4" { indemnizacionDespido := true, baseIndemnizacion := 3 * smi } = .robusto := by decide +kernel
example : veredictoEfecto "3.n4" { indemnizacionDespido := true, baseIndemnizacion := 3 * smi + 1 } = .contradictorio := by decide +kernel

-- a32.4
example : veredictoEfecto "4.n2" { creditoSalarial := true, diasDesdeExigibilidad := 400 } = .robusto := by decide +kernel
example : veredictoEfecto "4.n2" { creditoSalarial := true, diasDesdeExigibilidad := 300 } = .contradictorio := by decide +kernel
example : veredictoEfecto "4.n2" { creditoSalarial := true, diasDesdeExigibilidad := 365 } = .contradictorio := by decide +kernel

-- a32.5
example : veredictoEfecto "5.n1" { concurrenOtrosCreditos := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n2" { concurso := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n1" { } = .contradictorio := by decide +kernel
example : veredictoEfecto "5.n2" { concurso := true, concurrenOtrosCreditos := true } = .robusto := by decide +kernel

end ET.A32
