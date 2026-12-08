import LexBOE
/-!
# Disposición adicional vigesimonovena — presencia equilibrada en los órganos de
las asociaciones empresariales

Modelado:
* El artículo tiene dos párrafos sin numerar; se toman como apartados 1 y 2.
* Los porcentajes se codifican como números enteros de 0 a 100: el texto fija los
  límites exactos (60 % y 40 %), sin término abierto. El «principio de representación
  paritaria y presencia equilibrada» se concreta en esa banda, por lo que no lleva
  `Bool` de `Lectura`.
* «explicación motivada»: que una explicación sea «motivada» es un término abierto;
  se cuantifica sobre él mediante un `Bool` de `Lectura`.
* ref: «el artículo 87 de esta ley» (las asociaciones empresariales a las que se
  refiere el texto) — no se formaliza.
-/

namespace ET.Da_8
open LexBOE

/-- Hechos de una situación sobre los órganos de una asociación empresariales. -/
structure Caso where
  /-- La asociación tiene órganos de representación, gobierno y administración. -/
  hayOrganos : Bool := true
  porcentajeMujeres : Nat := 50   -- porcentaje de miembros del sexo femenino
  porcentajeHombres : Nat := 50   -- porcentaje de miembros del sexo masculino
  explicaCausas : Bool := false   -- se da explicación de las causas
  explicaMedidas : Bool := false  -- se da explicación de las medidas adoptadas
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «se proporcionará una explicación motivada de las causas…»: ¿la explicación
  dada es «motivada»? -/
  explicacionMotivada : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

/-- Porcentaje del sexo menos representado. -/
def porcentajeMenosRepresentado (s : Caso) : Nat :=
  if s.porcentajeMujeres ≤ s.porcentajeHombres then s.porcentajeMujeres
  else s.porcentajeHombres

/-- Presencia equilibrada: personas de cada sexo dentro de la banda 40 %–60 %. -/
def cumplePresenciaEquilibrada (s : Caso) : Bool :=
  40 ≤ s.porcentajeMujeres && s.porcentajeMujeres ≤ 60 &&
  40 ≤ s.porcentajeHombres && s.porcentajeHombres ≤ 60

def normas (L : Lectura) : Normas Caso := [
  -- Apartado 1 (primer párrafo).
  { id := "1.n1", modalidad := .obligacion, destinatario := "las asociaciones empresariales",
    texto := "se nombrarán atendiendo al principio de representación paritaria y presencia equilibrada entre mujeres y hombres",
    supuesto := fun s => s.hayOrganos,
    conducta := fun s => cumplePresenciaEquilibrada s },
  { id := "1.n2", modalidad := .prohibicion, destinatario := "las asociaciones empresariales",
    texto := "las personas de cada sexo no superen el sesenta por ciento",
    supuesto := fun s => s.hayOrganos,
    conducta := fun s => s.porcentajeMujeres > 60 || s.porcentajeHombres > 60 },
  { id := "1.n3", modalidad := .prohibicion, destinatario := "las asociaciones empresariales",
    texto := "ni sean menos del cuarenta por ciento",
    supuesto := fun s => s.hayOrganos,
    conducta := fun s => s.porcentajeMujeres < 40 || s.porcentajeHombres < 40 },
  -- Apartado 2 (segundo párrafo).
  { id := "2.n1", modalidad := .obligacion, destinatario := "las asociaciones empresariales",
    texto := "se proporcionará una explicación motivada de las causas, así como de las medidas adoptadas para alcanzar ese porcentaje",
    supuesto := fun s => s.hayOrganos && porcentajeMenosRepresentado s < 40,
    conducta := fun s => s.explicaCausas && s.explicaMedidas && L.explicacionMotivada }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

def veredictoInfraccion (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

/-- Composición equilibrada (50 % / 50 %): conforme en toda lectura. -/
example : veredictoConforme { porcentajeMujeres := 50, porcentajeHombres := 50 } = .robusto := by decide +kernel

/-- Límites exactos (60 % / 40 %): conforme en toda lectura. -/
example : veredictoConforme { porcentajeMujeres := 60, porcentajeHombres := 40 } = .robusto := by decide +kernel

/-- 70 % / 30 %: se superan el 60 % y el 40 %; infracción en toda lectura. -/
example : veredictoConforme { porcentajeMujeres := 70, porcentajeHombres := 30 } = .contradictorio := by decide +kernel

/-- Sin órganos de los que trata la ley, ningún supuesto aplica. -/
example : veredictoConforme { hayOrganos := false, porcentajeMujeres := 90, porcentajeHombres := 10 } = .robusto := by decide +kernel

/-- 70 % / 30 %: la prohibición del 60 % se infringe en toda lectura. -/
example : veredictoInfraccion "1.n2" { porcentajeMujeres := 70, porcentajeHombres := 30 } = .robusto := by decide +kernel

/-- Menos del 40 % y explicación dada: la infracción de la obligación de explicar
depende de si la explicación es «motivada». -/
example : veredictoInfraccion "2.n1"
    { porcentajeMujeres := 70, porcentajeHombres := 30,
      explicaCausas := true, explicaMedidas := true }
    = .interpretativo := by decide +kernel

/-- Menos del 40 % sin explicar las causas: la obligación se infringe en toda lectura. -/
example : veredictoInfraccion "2.n1"
    { porcentajeMujeres := 70, porcentajeHombres := 30,
      explicaCausas := false, explicaMedidas := true }
    = .robusto := by decide +kernel

/-- Con el 40 % exacto no se «no alcanza el cuarenta por ciento»: la obligación no
aplica nunca. -/
example : veredictoInfraccion "2.n1" { porcentajeMujeres := 60, porcentajeHombres := 40 } = .contradictorio := by decide +kernel

/-- Composición equilibrada: la obligación de explicar no aplica. -/
example : veredictoInfraccion "2.n1" { porcentajeMujeres := 50, porcentajeHombres := 50 } = .contradictorio := by decide +kernel

end ET.Da_8
