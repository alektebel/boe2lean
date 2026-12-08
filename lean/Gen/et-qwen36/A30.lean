import LexBOE
/-!
# ET art. 30 — Imposibilidad de la prestación

Modelado:
* Dinero en céntimos (`salarioDebido`, `salarioPagado`, `salarioPerdido`).
* El término abierto «impedimentos imputables al mismo y no al trabajador» es un `Bool`
  de `Lectura`; los veredictos cuantifican sobre él.
* La prohibición de compensar (0.n2) se modela sobre los hechos del retraso: el paso
  previo la extrae sin términos abiertos, de modo que no cuantifica sobre la
  imputabilidad (que sí condiciona el derecho a salario, 0.n1).
-/

namespace ET.A30
open LexBOE

/-- Hechos de una situación de imposibilidad de la prestación. -/
structure Caso where
  contratoVigente : Bool := true
  noPudoPrestarServicios : Bool := false
  retrasoEmpresario : Bool := false      -- el empresario se retrasa en darle trabajo
  salarioDebido : Centimos := 0          -- salario correspondiente al período
  salarioPagado : Centimos := 0
  salarioPerdido : Centimos := 0
  otroTrabajoRealizadoEnOtroTiempo : Bool := false
  compensacionImputada : Bool := false   -- se compensa el salario perdido con otro trabajo
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «por impedimentos imputables al mismo y no al trabajador»: ¿los impedimentos que
  retrasan el trabajo son imputables al empresario y no al trabajador? -/
  impedimentoImputable : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .derecho, destinatario := "el trabajador",
    texto := "este conservará el derecho a su salario",
    supuesto := fun s => s.contratoVigente && s.noPudoPrestarServicios && s.retrasoEmpresario
      && L.impedimentoImputable,
    conducta := fun s => s.salarioPagado >= s.salarioDebido },
  -- El antecedent completo (incluida la imputabilidad, término abierto) se lee en 0.n1;
  -- la prohibición de compensar se modela sobre los hechos del retraso (hint: n2 sin
  -- términos abiertos).
  { id := "0.n2", modalidad := .prohibicion, destinatario := "el empresario",
    texto := "sin que pueda hacérsele compensar el que perdió con otro trabajo realizado en otro tiempo",
    supuesto := fun s => s.contratoVigente && s.noPudoPrestarServicios && s.retrasoEmpresario
      && s.otroTrabajoRealizadoEnOtroTiempo && s.salarioPerdido > 0,
    conducta := fun s => s.compensacionImputada }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Contrato vigente, retraso imputable, salario pagado íntegro y sin compensación:
conforme en toda lectura. -/
example : veredictoConforme
    { noPudoPrestarServicios := true, retrasoEmpresario := true,
      salarioDebido := 100000, salarioPagado := 100000, salarioPerdido := 100000 }
    = .robusto := by decide +kernel

/-- El empresario compensa el salario perdido con otro trabajo: la prohibición 0.n2 se
infringe en toda lectura (no cuantifica sobre la imputabilidad). -/
example : veredictoConforme
    { noPudoPrestarServicios := true, retrasoEmpresario := true,
      salarioDebido := 100000, salarioPagado := 100000, salarioPerdido := 100000,
      otroTrabajoRealizadoEnOtroTiempo := true, compensacionImputada := true }
    = .contradictorio := by decide +kernel

/-- Retraso imputable pero salario no pagado: la infracción de 0.n1 depende de si los
impedimentos son «imputables al mismo y no al trabajador». -/
example : veredictoConforme
    { noPudoPrestarServicios := true, retrasoEmpresario := true,
      salarioDebido := 100000, salarioPagado := 0, salarioPerdido := 100000 }
    = .interpretativo := by decide +kernel

/-- Sin retraso empresarial: ninguna norma aplica, conforme en toda lectura. -/
example : veredictoConforme
    { noPudoPrestarServicios := true, retrasoEmpresario := false,
      salarioDebido := 100000, salarioPagado := 0, salarioPerdido := 100000 }
    = .robusto := by decide +kernel

end ET.A30
