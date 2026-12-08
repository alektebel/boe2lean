import LexBOE
/-!
# ET art. 62 — Delegados de personal

Modelado:
* Sin términos abiertos: «por mayoría», «sufragio libre, personal, secreto y directo»
  y los rangos de plantilla son conceptos cerrados. `Lectura := Unit`.
* La regla de número de delegados se separa en dos normas (≤ 30 → 1; 31-49 → 3).
* ref: ET art. 64 (competencias de los comités de empresa), ET art. 65 (sigilo profesional).
-/

namespace ET.A62
open LexBOE

abbrev Lectura := Unit

/-- Hechos de una situación sobre delegados de personal. -/
structure Caso where
  numTrabajadores : Nat := 0
  decisionMayoria : Bool := false       -- los trabajadores decidieron por mayoría (6-10)
  sufragioCorrecto : Bool := true       -- elección con sufragio libre, personal, secreto y directo
  numDelegados : Nat := 0               -- número de delegados elegidos
  ejercicioMancomunado : Bool := true   -- los delegados ejercen mancomunadamente
  competenciasRespetadas : Bool := true -- las competencias de comité son respetadas
  observanSigilo : Bool := true         -- los delegados observan el sigilo profesional
  deriving Repr

/-- ¿Procede la representación por delegados de personal?
11-49 trabajadores siempre; 6-10 sólo si los trabajadores lo deciden por mayoría. -/
def delegadosProceden (s : Caso) : Bool :=
  (s.numTrabajadores > 10 && s.numTrabajadores < 50) ||
  (s.numTrabajadores ≥ 6 && s.numTrabajadores ≤ 10 && s.decisionMayoria)

def normas (_L : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .definicion, destinatario := "los delegados de personal",
    texto := "La representación de los trabajadores en la empresa o centro de trabajo que tengan menos de cincuenta y más de diez trabajadores corresponde a los delegados de personal",
    supuesto := fun s => s.numTrabajadores > 10 && s.numTrabajadores < 50,
    conducta := fun _ => true },
  { id := "1.n2", modalidad := .permiso, destinatario := "los trabajadores",
    texto := "Igualmente podrá haber un delegado de personal en aquellas empresas o centros que cuenten entre seis y diez trabajadores, si así lo decidieran estos por mayoría",
    supuesto := fun s => s.numTrabajadores ≥ 6 && s.numTrabajadores ≤ 10 && s.decisionMayoria,
    conducta := fun _ => true },
  { id := "1.n3", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "Los trabajadores elegirán, mediante sufragio libre, personal, secreto y directo a los delegados de personal",
    supuesto := fun s => delegadosProceden s,
    conducta := fun s => s.sufragioCorrecto },
  { id := "1.n4", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "hasta treinta trabajadores, uno",
    supuesto := fun s => delegadosProceden s && s.numTrabajadores ≤ 30,
    conducta := fun s => s.numDelegados == 1 },
  { id := "1.n5", modalidad := .obligacion, destinatario := "Los trabajadores",
    texto := "de treinta y uno a cuarenta y nueve, tres",
    supuesto := fun s => delegadosProceden s && s.numTrabajadores ≥ 31 && s.numTrabajadores ≤ 49,
    conducta := fun s => s.numDelegados == 3 },
  { id := "2.n1", modalidad := .obligacion, destinatario := "Los delegados de personal",
    texto := "Los delegados de personal ejercerán mancomunadamente ante el empresario la representación para la que fueron elegidos",
    supuesto := fun s => delegadosProceden s,
    conducta := fun s => s.ejercicioMancomunado },
  -- ref: ET art. 64 (competencias de los comités de empresa)
  { id := "2.n2", modalidad := .derecho, destinatario := "Los delegados de personal",
    texto := "tendrán las mismas competencias establecidas para los comités de empresa",
    supuesto := fun s => delegadosProceden s,
    conducta := fun s => s.competenciasRespetadas },
  -- ref: ET art. 65 (sigilo profesional de los miembros de comités de empresa)
  { id := "2.n3", modalidad := .obligacion, destinatario := "Los delegados de personal",
    texto := "Los delegados de personal observarán las normas que sobre sigilo profesional están establecidas para los miembros de comités de empresa en el artículo 65",
    supuesto := fun s => delegadosProceden s,
    conducta := fun s => s.observanSigilo }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun (_ : Lectura) => conforme (normas ()) s

/-- 40 trabajadores, sufragio correcto, 3 delegados: conforme. -/
example : veredictoConforme { numTrabajadores := 40, sufragioCorrecto := true, numDelegados := 3 } = .robusto := by decide +kernel

/-- 40 trabajadores, sufragio incorrecto: infracción de 1.n3. -/
example : veredictoConforme { numTrabajadores := 40, sufragioCorrecto := false, numDelegados := 3 } = .contradictorio := by decide +kernel

/-- 20 trabajadores, 3 delegados: deberían ser 1 (1.n4); infracción. -/
example : veredictoConforme { numTrabajadores := 20, numDelegados := 3 } = .contradictorio := by decide +kernel

/-- 8 trabajadores, mayoría a favor, 1 delegado: conforme (1.n2, 1.n4). -/
example : veredictoConforme { numTrabajadores := 8, decisionMayoria := true, sufragioCorrecto := true, numDelegados := 1 } = .robusto := by decide +kernel

/-- 35 trabajadores, 3 delegados, resto correcto: conforme (a2). -/
example : veredictoConforme { numTrabajadores := 35, sufragioCorrecto := true, numDelegados := 3 } = .robusto := by decide +kernel

/-- 40 trabajadores, no ejercen mancomunadamente: infracción de 2.n1. -/
example : veredictoConforme { numTrabajadores := 40, sufragioCorrecto := true, numDelegados := 3, ejercicioMancomunado := false } = .contradictorio := by decide +kernel

/-- 40 trabajadores, no observan sigilo: infracción de 2.n3. -/
example : veredictoConforme { numTrabajadores := 40, sufragioCorrecto := true, numDelegados := 3, observanSigilo := false } = .contradictorio := by decide +kernel

/-- 40 trabajadores, competencias no respetadas: infracción del derecho 2.n2. -/
example : veredictoConforme { numTrabajadores := 40, sufragioCorrecto := true, numDelegados := 3, competenciasRespetadas := false } = .contradictorio := by decide +kernel

end ET.A62
