import LexBOE
/-!
# ET art. 14 — Periodo de prueba (calibración, a mano)

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador: el ET cuenta meses
  de calendario).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A14
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de periodo de prueba. -/
structure Caso where
  pactoEscrito : Bool := true
  hayPeriodoPrueba : Bool := true
  duracionPrueba : Nat := 0            -- días
  tecnicoTitulado : Bool := false
  plantilla : Nat := 100               -- personas trabajadoras de la empresa
  duracionDeterminada : Bool := false
  duracionContrato : Nat := 0          -- días, si es de duración determinada
  convenioPreveDuracionSuperior : Bool := false
  yaDesempenoMismasFunciones : Bool := false
  empresaRealizaExperiencias : Bool := true
  trabajadorRealizaExperiencias : Bool := true
  -- a14.2
  resolucionEmpresarialEnPrueba : Bool := false
  trabajadoraEmbarazadaOMaternidad : Bool := false   -- dentro de la ventana protegida
  -- a14.3
  superadaSinDesistimiento : Bool := false
  plenosEfectos : Bool := false
  antiguedadComputaPrueba : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a14.1 «salvo que se justifique en el propio convenio colectivo una duración superior
  por la naturaleza del empleo…»: ¿está justificada la duración del convenio? -/
  convenioJustifica : Bool
  /-- a14.1 «se reducirá en esta misma proporción»: ¿la base es el mes de los contratos
  ≥ 6 meses (true) o el límite general del puesto (false)? -/
  proporcionSobreUnMes : Bool
  /-- a14.2 «salvo que concurran motivos no relacionados con el embarazo o maternidad». -/
  motivosNoRelacionados : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

/-- Límite general según el puesto y el tamaño de la empresa. -/
def limiteGeneral (s : Caso) : Nat :=
  if s.tecnicoTitulado then 6 * mes else if s.plantilla < 25 then 3 * mes else 2 * mes

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .permiso, destinatario := "empresa y persona trabajadora",
    texto := "Podrá concertarse por escrito un periodo de prueba",
    supuesto := fun s => s.pactoEscrito, conducta := fun s => s.hayPeriodoPrueba },
  -- «En todo caso, su duración no podrá superar los límites máximos … salvo que se justifique
  -- en el propio convenio colectivo una duración superior»
  { id := "n2", modalidad := .permiso, excepcionDe := ["n3", "n4", "n5"],
    texto := "salvo que se justifique en el propio convenio colectivo una duración superior",
    supuesto := fun s => s.convenioPreveDuracionSuperior && L.convenioJustifica,
    conducta := fun s => s.duracionPrueba > limiteGeneral s },
  { id := "n3", modalidad := .prohibicion,
    texto := "no podrá exceder de seis meses para técnicos y técnicas tituladas",
    supuesto := fun s => s.hayPeriodoPrueba && s.tecnicoTitulado,
    conducta := fun s => s.duracionPrueba > 6 * mes },
  { id := "n4", modalidad := .prohibicion,
    texto := "ni de dos meses para las demás personas trabajadoras",
    supuesto := fun s => s.hayPeriodoPrueba && !s.tecnicoTitulado,
    conducta := fun s => s.duracionPrueba > 2 * mes },
  -- El texto no marca esta regla como excepción de n4; sin ella, n4 la contradice.
  { id := "n5", modalidad := .prohibicion, excepcionDe := ["n4"], implicita := true,
    texto := "En las empresas de menos de veinticinco personas trabajadoras, el periodo de prueba no podrá exceder de tres meses",
    supuesto := fun s => s.hayPeriodoPrueba && !s.tecnicoTitulado && s.plantilla < 25,
    conducta := fun s => s.duracionPrueba > 3 * mes },
  { id := "n6", modalidad := .prohibicion,
    texto := "el periodo de prueba no podrá exceder de un mes",
    supuesto := fun s => s.hayPeriodoPrueba && s.duracionDeterminada && s.duracionContrato ≥ 6 * mes,
    conducta := fun s => s.duracionPrueba > mes },
  { id := "n7", modalidad := .prohibicion,
    texto := "el periodo de prueba se reducirá en esta misma proporción",
    supuesto := fun s => s.hayPeriodoPrueba && s.duracionDeterminada && s.duracionContrato < 6 * mes,
    conducta := fun s =>
      let base := if L.proporcionSobreUnMes then mes else limiteGeneral s
      s.duracionPrueba > proporcional base s.duracionContrato (6 * mes) },
  { id := "n8", modalidad := .obligacion, destinatario := "La empresa",
    texto := "obligadas a realizar las experiencias que constituyan el objeto de la prueba",
    supuesto := fun s => s.hayPeriodoPrueba, conducta := fun s => s.empresaRealizaExperiencias },
  { id := "n9", modalidad := .obligacion, destinatario := "la persona trabajadora",
    texto := "obligadas a realizar las experiencias que constituyan el objeto de la prueba",
    supuesto := fun s => s.hayPeriodoPrueba, conducta := fun s => s.trabajadorRealizaExperiencias },
  { id := "n10", modalidad := .nulidad,
    texto := "Será nulo el pacto que establezca un periodo de prueba",
    supuesto := fun s => s.yaDesempenoMismasFunciones, conducta := fun s => s.hayPeriodoPrueba },
  -- a14.2
  { id := "n11", modalidad := .nulidad,
    texto := "La resolución a instancia empresarial será nula",
    supuesto := fun s => s.trabajadoraEmbarazadaOMaternidad,
    conducta := fun s => s.resolucionEmpresarialEnPrueba },
  { id := "n12", modalidad := .efecto, excepcionDe := ["n11"],
    texto := "salvo que concurran motivos no relacionados con el embarazo o maternidad",
    supuesto := fun _ => L.motivosNoRelacionados, conducta := fun _ => true },
  -- a14.3
  { id := "n13", modalidad := .efecto,
    texto := "el contrato producirá plenos efectos",
    supuesto := fun s => s.superadaSinDesistimiento, conducta := fun s => s.plenosEfectos }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Técnico titulado, 7 meses de prueba, sin convenio: infracción en toda lectura. -/
example : veredictoConforme { tecnicoTitulado := true, duracionPrueba := 7 * mes } = .contradictorio := by decide +kernel

/-- Técnico, 6 meses exactos: conforme. -/
example : veredictoConforme { tecnicoTitulado := true, duracionPrueba := 6 * mes } = .robusto := by decide +kernel

/-- No técnico, empresa grande, 3 meses: infracción. -/
example : veredictoConforme { duracionPrueba := 3 * mes } = .contradictorio := by decide +kernel

/-- No técnico, empresa de 10, 3 meses: conforme, pero sólo gracias a la excepción implícita n5. -/
example : veredictoConforme { plantilla := 10, duracionPrueba := 3 * mes } = .robusto := by decide +kernel

/-- Convenio que prevé 8 meses para un técnico: depende de si la duración «se justifica». -/
example : veredictoConforme
    { tecnicoTitulado := true, duracionPrueba := 8 * mes, convenioPreveDuracionSuperior := true }
    = .interpretativo := by decide +kernel

/-- Contrato temporal de 4 meses, no técnico, 25 días de prueba: el límite proporcional es
20 días (base un mes) o 40 (base dos meses). «En esta misma proporción» es ambiguo. -/
example : veredictoConforme
    { duracionDeterminada := true, duracionContrato := 4 * mes, duracionPrueba := 25 }
    = .interpretativo := by decide +kernel

/-- …y con 15 días es conforme en ambas lecturas. -/
example : veredictoConforme
    { duracionDeterminada := true, duracionContrato := 4 * mes, duracionPrueba := 15 }
    = .robusto := by decide +kernel

/-- Contrato temporal de un año, técnico, 2 meses de prueba: n6 (un mes) lo prohíbe. -/
example : veredictoConforme
    { tecnicoTitulado := true, duracionDeterminada := true, duracionContrato := 12 * mes,
      duracionPrueba := 2 * mes } = .contradictorio := by decide +kernel

/-- Pacto de prueba con quien ya desempeñó las mismas funciones: nulo siempre. -/
example : veredictoEfecto "n10" { yaDesempenoMismasFunciones := true } = .robusto := by decide +kernel

/-- Desistimiento empresarial de una trabajadora embarazada: la nulidad depende de si
concurren «motivos no relacionados». -/
example : veredictoEfecto "n11"
    { resolucionEmpresarialEnPrueba := true, trabajadoraEmbarazadaOMaternidad := true }
    = .interpretativo := by decide +kernel

end ET.A14
