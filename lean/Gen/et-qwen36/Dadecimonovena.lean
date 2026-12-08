import LexBOE
/-!
# ET disposición adicional decimonovena — Cálculo de indemnizaciones en jornada reducida

Modelado:
* Dinero en céntimos (`Centimos`).
* El «plazo máximo legalmente establecido» para cada reducción lo fijan otras normas
  (ET arts. 37.4, 37.5, 37.6, 37.8); no se formaliza su contenido, sólo se registra
  si ha transcurrido.
* El texto es declarativo («será»); se modela como `obligacion` para que el uso del
  salario reducido en el cálculo de la indemnización sea evaluable como infracción.
* Sin términos abiertos: `Lectura := Unit`.
-/

namespace ET.Dadecimonovena
open LexBOE

abbrev Lectura := Unit

/-- Hechos de una situación de cálculo de indemnización con jornada reducida o parcial. -/
structure Caso where
  reduccion374 : Bool := false   -- art. 37.4, párrafo final
  reduccion375 : Bool := false   -- art. 37.5
  reduccion376 : Bool := false   -- art. 37.6
  reduccion378 : Bool := false   -- art. 37.8
  parcial484 : Bool := false     -- séptimo párrafo del art. 48.4
  parcial485 : Bool := false     -- segundo párrafo del art. 48.5
  parcial48bis : Bool := false   -- art. 48 bis
  plazoMaximoTranscurrido : Bool := false
  salarioSinReduccion : Centimos := 0
  salarioConReduccion : Centimos := 0
  salarioBase : Centimos := 0    -- salario tenido en cuenta en el cálculo
  deriving Repr

def normas (_L : Lectura) : Normas Caso := [
  -- ref: ET art. 37.4 (párrafo final), 37.5, 37.6 y 37.8
  { id := "1.n1", modalidad := .obligacion,
    destinatario := "el cálculo de las indemnizaciones previstas en esta ley",
    texto := "el salario a tener en cuenta a efectos del cálculo de las indemnizaciones previstas en esta ley será el que hubiera correspondido a la persona trabajadora sin considerar la reducción de jornada efectuada",
    supuesto := fun s =>
      (s.reduccion374 || s.reduccion375 || s.reduccion376 || s.reduccion378)
      && !s.plazoMaximoTranscurrido,
    conducta := fun s => s.salarioBase == s.salarioSinReduccion },
  -- ref: ET art. 48.4 (séptimo párrafo), 48.5 (segundo párrafo) y 48 bis
  { id := "2.n1", modalidad := .obligacion,
    destinatario := "el cálculo de las indemnizaciones previstas en esta ley",
    texto := "será de aplicación lo dispuesto en el párrafo anterior",
    supuesto := fun s =>
      (s.parcial484 || s.parcial485 || s.parcial48bis) && !s.plazoMaximoTranscurrido,
    conducta := fun s => s.salarioBase == s.salarioSinReduccion }
]

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- Reducción del art. 37.4, plazo no transcurrido, salario base = salario sin reducción:
conforme en toda lectura. -/
example : veredictoConforme
    { reduccion374 := true, salarioSinReduccion := 300000, salarioBase := 300000 }
    = .robusto := by decide +kernel

/-- Reducción del art. 37.4, plazo no transcurrido, pero se usa el salario reducido:
infracción en toda lectura. -/
example : veredictoConforme
    { reduccion374 := true, salarioSinReduccion := 300000, salarioConReduccion := 200000,
      salarioBase := 200000 }
    = .contradictorio := by decide +kernel

/-- Reducción del art. 37.4 con el plazo máximo ya transcurrido: la regla no alcanza,
aunque se use el salario reducido. -/
example : veredictoConforme
    { reduccion374 := true, plazoMaximoTranscurrido := true, salarioSinReduccion := 300000,
      salarioBase := 200000 }
    = .robusto := by decide +kernel

/-- Ejercicio a tiempo parcial del derecho del art. 48.4, plazo no transcurrido, salario
base correcto: conforme. -/
example : veredictoConforme
    { parcial484 := true, salarioSinReduccion := 300000, salarioBase := 300000 }
    = .robusto := by decide +kernel

/-- Ejercicio a tiempo parcial del art. 48 bis, plazo no transcurrido, salario reducido:
infracción. -/
example : veredictoConforme
    { parcial48bis := true, salarioSinReduccion := 300000, salarioBase := 200000 }
    = .contradictorio := by decide +kernel

/-- Ejercicio a tiempo parcial del art. 48.5 con plazo transcurrido: la regla no alcanza. -/
example : veredictoConforme
    { parcial485 := true, plazoMaximoTranscurrido := true, salarioSinReduccion := 300000,
      salarioBase := 200000 }
    = .robusto := by decide +kernel

end ET.Dadecimonovena
