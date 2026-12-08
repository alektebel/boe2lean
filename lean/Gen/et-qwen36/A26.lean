import LexBOE
/-!
# ET art. 26 — Del salario

Modelado:
* Dinero en céntimos (`Centimos`); el SMI se introduce como dato de la situación.
* Cada término abierto («como consecuencia de su actividad laboral», «en su caso»,
  «conforme a los criterios que a tal efecto se pacten») es un `Bool` de `Lectura`;
  los veredictos cuantifican sobre ellos.
* Las definiciones del apartado 2 («no tendrán la consideración de salario») no infringen
  ni producen efecto en el sentido de LexBOE, por lo que se comprueban con `veredictoAplica`.
-/

namespace ET.A26
open LexBOE

/-- Hechos de una situación salarial. Importes en céntimos. -/
structure Caso where
  -- a26.1
  percepcionesEconomicas : Bool := true
  esSalario : Bool := true
  haySalarioEspecie : Bool := false
  cepEspecie : Nat := 0                  -- céntimos
  percepcionesSalariales : Nat := 100000 -- céntimos
  dineroEnDinero : Nat := 0              -- céntimos
  sMI : Nat := 1134000                   -- céntimos (salario mínimo interprofesional)
  -- a26.2
  indemnizacionesOSuplidos : Bool := false
  prestacionesSS : Bool := false
  indemnizacionesTraslados : Bool := false
  -- a26.3
  estructuraDeterminada : Bool := true
  salarioBaseIncluido : Bool := true
  complementosIncluidos : Bool := false
  criteriosRespetados : Bool := true
  pactoConsolidabilidad : Bool := true
  complementoVinculado : Bool := false   -- al puesto de trabajo o a situación/resultados
  acuerdoEnContrario : Bool := false
  -- a26.4
  cargasSatisfechas : Bool := true
  pactoEnContrario : Bool := false
  -- a26.5
  salariosMasFavorables : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a26.2 «por los gastos realizados como consecuencia de su actividad laboral»:
  ¿el gasto es consecuencia de la actividad laboral (true) o basta con que exista? -/
  gastosConsecuenciaLaboral : Bool
  /-- a26.3 «en su caso, complementos salariales»: ¿proceden complementos (true) o sólo
  cabe salario base (false)? -/
  complementosProceden : Bool
  /-- a26.3 «conforme a los criterios que a tal efecto se pacten»: ¿existen criterios
  pactados que vinculen al empresario? -/
  criteriosPactados : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a26.1
  { id := "1.n1", modalidad := .definicion,
    texto := "Se considerará salario la totalidad de las percepciones económicas de los trabajadores, en dinero o en especie, por la prestación profesional de los servicios laborales por cuenta ajena, ya retribuyan el trabajo efectivo, cualquiera que sea la forma de remuneración, o los periodos de descanso computables como de trabajo.",
    supuesto := fun s => s.percepcionesEconomicas, conducta := fun s => s.esSalario },
  -- ref: ET art. 2 (relaciones laborales de carácter especial), no se formaliza
  { id := "1.n2", modalidad := .prohibicion,
    texto := "el salario en especie podrá superar el treinta por ciento de las percepciones salariales del trabajador",
    supuesto := fun s => s.haySalarioEspecie,
    conducta := fun s => s.cepEspecie * 10 > 3 * s.percepcionesSalariales },
  { id := "1.n3", modalidad := .prohibicion,
    texto := "ni dar lugar a la minoración de la cuantía íntegra en dinero del salario mínimo interprofesional",
    supuesto := fun s => s.haySalarioEspecie,
    conducta := fun s => s.dineroEnDinero < s.sMI },
  -- a26.2
  { id := "2.n1", modalidad := .definicion,
    texto := "No tendrán la consideración de salario las cantidades percibidas por el trabajador en concepto de indemnizaciones o suplidos por los gastos realizados como consecuencia de su actividad laboral",
    supuesto := fun s => s.indemnizacionesOSuplidos && L.gastosConsecuenciaLaboral,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .definicion,
    texto := "las prestaciones e indemnizaciones de la Seguridad Social",
    supuesto := fun s => s.prestacionesSS, conducta := fun _ => true },
  { id := "2.n3", modalidad := .definicion,
    texto := "las indemnizaciones correspondientes a traslados, suspensiones o despidos",
    supuesto := fun s => s.indemnizacionesTraslados, conducta := fun _ => true },
  -- a26.3
  { id := "3.n1", modalidad := .obligacion, destinatario := "negociación colectiva o contrato individual",
    texto := "Mediante la negociación colectiva o, en su defecto, el contrato individual, se determinará la estructura del salario",
    supuesto := fun _ => true, conducta := fun s => s.estructuraDeterminada },
  { id := "3.n2", modalidad := .obligacion,
    texto := "que deberá comprender el salario base",
    supuesto := fun s => s.estructuraDeterminada, conducta := fun s => s.salarioBaseIncluido },
  { id := "3.n3", modalidad := .definicion,
    texto := "como retribución fijada por unidad de tiempo o de obra",
    supuesto := fun s => s.salarioBaseIncluido, conducta := fun _ => true },
  { id := "3.n4", modalidad := .definicion,
    texto := "complementos salariales fijados en función de circunstancias relativas a las condiciones personales del trabajador, al trabajo realizado o a la situación y resultados de la empresa",
    supuesto := fun s => L.complementosProceden && s.complementosIncluidos,
    conducta := fun _ => true },
  { id := "3.n5", modalidad := .obligacion,
    texto := "que se calcularán conforme a los criterios que a tal efecto se pacten",
    supuesto := fun s => s.complementosIncluidos && L.criteriosPactados,
    conducta := fun s => s.criteriosRespetados },
  { id := "3.n6", modalidad := .obligacion,
    texto := "Igualmente se pactará el carácter consolidable o no de dichos complementos salariales",
    supuesto := fun s => s.complementosIncluidos, conducta := fun s => s.pactoConsolidabilidad },
  { id := "3.n7", modalidad := .efecto,
    texto := "no teniendo el carácter de consolidables",
    supuesto := fun s => s.complementoVinculado, conducta := fun _ => true },
  -- «salvo acuerdo en contrario»: esta norma excepciona a 3.n7
  { id := "3.n8", modalidad := .efecto, excepcionDe := ["3.n7"],
    texto := "salvo acuerdo en contrario",
    supuesto := fun s => s.complementoVinculado && s.acuerdoEnContrario,
    conducta := fun _ => true },
  -- a26.4
  { id := "4.n1", modalidad := .obligacion, destinatario := "el trabajador",
    texto := "Todas las cargas fiscales y de Seguridad Social a cargo del trabajador serán satisfechas por el mismo",
    supuesto := fun _ => true, conducta := fun s => s.cargasSatisfechas },
  { id := "4.n2", modalidad := .nulidad,
    texto := "siendo nulo todo pacto en contrario",
    supuesto := fun s => s.pactoEnContrario, conducta := fun _ => true },
  -- a26.5
  { id := "5.n1", modalidad := .efecto,
    texto := "Operará la compensación y absorción cuando los salarios realmente abonados, en su conjunto y cómputo anual, sean más favorables para los trabajadores que los fijados en el orden normativo o convencional de referencia",
    supuesto := fun s => s.salariosMasFavorables, conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
/-- ¿Aplica la norma `id`? (para las definiciones, que no infringen ni producen efecto). -/
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

/-- Salario en especie del 40 % y dinero por debajo del SMI: infracción en toda lectura. -/
example : veredictoConforme
    { haySalarioEspecie := true, cepEspecie := 40000, dineroEnDinero := 0 }
    = .contradictorio := by decide +kernel

/-- Especie exactamente del 30 % y SMI íntegro en dinero: conforme. -/
example : veredictoConforme
    { haySalarioEspecie := true, cepEspecie := 30000, dineroEnDinero := 1134000 }
    = .robusto := by decide +kernel

/-- Especie del 0 % pero con el dinero por debajo del SMI: minoración prohibida. -/
example : veredictoConforme
    { haySalarioEspecie := true, cepEspecie := 0, dineroEnDinero := 1000000 }
    = .contradictorio := by decide +kernel

/-- Suplidos de gasto: ¿son «consecuencia de su actividad laboral»? -/
example : veredictoAplica "2.n1" { indemnizacionesOSuplidos := true } = .interpretativo := by decide +kernel

/-- Sin indemnizaciones ni suplidos, la exclusión del 2.n1 nunca aplica. -/
example : veredictoAplica "2.n1" { indemnizacionesOSuplidos := false } = .contradictorio := by decide +kernel

/-- Prestaciones de la Seguridad Social: excluidas de salario en toda lectura. -/
example : veredictoAplica "2.n2" { prestacionesSS := true } = .robusto := by decide +kernel

/-- Indemnizaciones por traslado: excluidas en toda lectura. -/
example : veredictoAplica "2.n3" { indemnizacionesTraslados := true } = .robusto := by decide +kernel

/-- Las definiciones del apartado 2 nunca infringen. -/
example : veredictoConforme { indemnizacionesOSuplidos := true } = .robusto := by decide +kernel

/-- Estructura salarial no determinada: infracción del 3.n1. -/
example : veredictoConforme { estructuraDeterminada := false } = .contradictorio := by decide +kernel

/-- Estructura sin salario base: infracción del 3.n2. -/
example : veredictoConforme { estructuraDeterminada := true, salarioBaseIncluido := false }
    = .contradictorio := by decide +kernel

/-- Complementos que no se calculan «conforme a los criterios pactados»: sólo infringe
si tales criterios existen y vinculan. -/
example : veredictoConforme
    { complementosIncluidos := true, criteriosRespetados := false }
    = .interpretativo := by decide +kernel

/-- Complementos sin pacto sobre su consolidabilidad: infracción del 3.n6. -/
example : veredictoConforme
    { complementosIncluidos := true, pactoConsolidabilidad := false }
    = .contradictorio := by decide +kernel

/-- Complemento vinculado al puesto, sin acuerdo en contrario: no consolidable. -/
example : veredictoEfecto "3.n7" { complementoVinculado := true } = .robusto := by decide +kernel

/-- …pero con acuerdo en contrario, la excepción 3.n8 desplaza la no consolidabilidad. -/
example : veredictoEfecto "3.n7" { complementoVinculado := true, acuerdoEnContrario := true }
    = .contradictorio := by decide +kernel

/-- Cargas a cargo del trabajador no satisfechas: infracción del 4.n1. -/
example : veredictoConforme { cargasSatisfechas := false } = .contradictorio := by decide +kernel

/-- Pacto en contrario sobre las cargas: nulo. -/
example : veredictoEfecto "4.n2" { pactoEnContrario := true } = .robusto := by decide +kernel

/-- Situación conforme por defecto. -/
example : veredictoConforme {} = .robusto := by decide +kernel

/-- Salarios abonados más favorables que los normativos: opera la compensación. -/
example : veredictoEfecto "5.n1" { salariosMasFavorables := true } = .robusto := by decide +kernel

/-- Sin salarios más favorables, la compensación y absorción no opera. -/
example : veredictoEfecto "5.n1" { salariosMasFavorables := false } = .contradictorio := by decide +kernel

/-- La compensación no infringe ninguna norma. -/
example : veredictoConforme { salariosMasFavorables := true } = .robusto := by decide +kernel

end ET.A26
