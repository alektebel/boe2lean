import LexBOE
/-!
# ET disposición adicional vigesimocuarta — Compromiso de reducción de la tasa de temporalidad

Modelado:
* Duraciones en días; «año» = 365 días (aproximación del formalizador).
* Los términos abiertos de cada apartado son `Bool` de `Lectura`; los veredictos
  cuantifican sobre todas las lecturas.
-/

namespace ET.Da_3
open LexBOE

def anio : Nat := 365

/-- Hechos de una situación relativa al compromiso de reducción de la temporalidad. -/
structure Caso where
  -- apartado 1
  evaluacionRealizada : Bool := false
  publicacionTasa : Bool := false
  diasDesdeUltimaEvaluacion : Nat := 0   -- días desde la última evaluación
  evaluacionRepetida : Bool := false
  -- apartado 2
  hayEvaluacionAnterior : Bool := false
  noAvanceGeneral : Bool := false        -- los resultados muestran que no se avanza en la tasa general
  noAvanceSectorial : Bool := false      -- los resultados muestran que no se avanza en la tasa sectorial
  propuestaElevada : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición (o ambigüedad). -/
structure Lectura where
  /-- a2 «ya sea en la general o en la de los diferentes sectores»: ¿la obligación se activa
  sólo si no se avanza en ambos ámbitos (true) o basta que no se avance en uno (false)? -/
  faltaEnAmbos : Bool
  /-- a2 «medidas adicionales»: ¿qué cuenta como medida «adicional» (nueva respecto a las
  ya vigentes)? -/
  medidasAdicionales : Bool
  /-- a2 «que permitan la consecución de dicho objetivo, general o sectorial»: ¿las medidas
  propuestas permiten alcanzar la reducción de la tasa? -/
  permitenObjetivo : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

/-- ¿Los resultados de la evaluación anterior muestran falta de avance? -/
def noAvance (s : Caso) (L : Lectura) : Bool :=
  if L.faltaEnAmbos then s.noAvanceGeneral && s.noAvanceSectorial
  else s.noAvanceGeneral || s.noAvanceSectorial

def normas (L : Lectura) : Normas Caso := [
  -- ref: Real Decreto-ley 32/2021, de 28 de diciembre
  { id := "1.n1", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "El Gobierno efectuará una evaluación de los resultados obtenidos por las medidas previstas en el Real Decreto-ley 32/2021",
    supuesto := fun _ => true, conducta := fun s => s.evaluacionRealizada },
  { id := "1.n2", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "procediendo a la publicación oficial, a estos efectos, de la tasa de temporalidad general y por sectores",
    supuesto := fun _ => true, conducta := fun s => s.publicacionTasa },
  { id := "1.n3", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "Dicha evaluación deberá repetirse cada dos años",
    supuesto := fun s => s.diasDesdeUltimaEvaluacion ≥ 2 * anio,
    conducta := fun s => s.evaluacionRepetida },
  { id := "2.n1", modalidad := .obligacion, destinatario := "el Gobierno",
    texto := "el Gobierno elevará a la mesa de diálogo social una propuesta de medidas adicionales que permitan la consecución de dicho objetivo",
    supuesto := fun s => s.hayEvaluacionAnterior && noAvance s L,
    conducta := fun s => s.propuestaElevada && L.medidasAdicionales && L.permitenObjetivo }
]

-- NO FORMALIZADO: «mediante el análisis de los datos de contratación temporal e indefinida
-- en enero del año 2025» queda implícito en la conducta de 1.n1; no se separa como hecho.
-- NO FORMALIZADO: «para su discusión y eventual acuerdo con los interlocutores sociales»
-- no es una obligación, sino una posibilidad posterior.

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- El Gobierno no ha efectuado la evaluación: infracción en toda lectura. -/
example : veredictoConforme { evaluacionRealizada := false, publicacionTasa := true }
  = .contradictorio := by decide +kernel

/-- Evaluación y publicación hechas, sin evaluación pendiente: conforme. -/
example : veredictoConforme { evaluacionRealizada := true, publicacionTasa := true }
  = .robusto := by decide +kernel

/-- Han pasado dos años sin repetir la evaluación: infracción. -/
example : veredictoConforme
    { evaluacionRealizada := true, publicacionTasa := true,
      diasDesdeUltimaEvaluacion := 2 * anio, evaluacionRepetida := false }
    = .contradictorio := by decide +kernel

/-- Dos años y evaluación repetida: conforme. -/
example : veredictoConforme
    { evaluacionRealizada := true, publicacionTasa := true,
      diasDesdeUltimaEvaluacion := 2 * anio, evaluacionRepetida := true }
    = .robusto := by decide +kernel

/-- Sin evaluación anterior, la obligación del apartado 2 no llega a aplicarse. -/
example : veredictoConforme
    { evaluacionRealizada := true, publicacionTasa := true, hayEvaluacionAnterior := false }
    = .robusto := by decide +kernel

/-- Falta de avance sólo en la tasa general y sin propuesta: depende de si «ya sea en la
general o en la de los diferentes sectores» exige falta de avance en ambos. -/
example : veredictoConforme
    { evaluacionRealizada := true, publicacionTasa := true, hayEvaluacionAnterior := true,
      noAvanceGeneral := true, noAvanceSectorial := false, propuestaElevada := false }
    = .interpretativo := by decide +kernel

/-- Falta de avance en ambos ámbitos y propuesta elevada: si la conducta cumple, depende de
cómo se lean «medidas adicionales» y «que permitan la consecución». -/
example : veredictoConforme
    { evaluacionRealizada := true, publicacionTasa := true, hayEvaluacionAnterior := true,
      noAvanceGeneral := true, noAvanceSectorial := true, propuestaElevada := true }
    = .interpretativo := by decide +kernel

/-- Falta de avance en ambos ámbitos y sin propuesta: infracción en toda lectura. -/
example : veredictoConforme
    { evaluacionRealizada := true, publicacionTasa := true, hayEvaluacionAnterior := true,
      noAvanceGeneral := true, noAvanceSectorial := true, propuestaElevada := false }
    = .contradictorio := by decide +kernel

end ET.Da_3
