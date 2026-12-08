import LexBOE
/-!
# ET disposición adicional octava — Código de Trabajo

Modelado:
* El artículo obliga al Gobierno a recoger las leyes laborales en un texto único
  (Código de Trabajo) y a incorporar sucesiva y periódicamente las disposiciones
  generales laborales.
* Los términos abiertos «sucesiva y periódicamente» y «el procedimiento que se fije
  por el Gobierno en cuanto a la técnica de incorporación» se modelan como `Bool` de
  `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.Daoctava
open LexBOE

/-- Hechos de una situación relativa al Código de Trabajo. -/
structure Caso where
  hayLeyesLaborales : Bool := true
  leyesRecogidas : Bool := false
  ordenadasEnTitulosSeparados : Bool := false
  unaLeyPorTitulo : Bool := false
  numeracionCorrelativa : Bool := false
  textoLiteralRespetado : Bool := false
  hayDisposicionesGenerales : Bool := false
  disposicionesIncorporadas : Bool := false
  incorporacionPeriodica : Bool := false
  procedimientoFijado : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «sucesiva y periódicamente»: ¿exige esta expresión una incorporación efectivamente
  periódica (true) o basta con que sea sucesiva/progresiva (false)? -/
  sucesivaYPediodica : Bool
  /-- «el procedimiento que se fije por el Gobierno en cuanto a la técnica de
  incorporación»: ¿la técnica debe ajustarse al procedimiento fijado por el Gobierno
  (true) o el Gobierno tiene discreción para no exigir un procedimiento concreto (false)? -/
  procedimientoGubernamental : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "recogerá en un texto único denominado Código de Trabajo, las distintas leyes orgánicas y ordinarias que, junto con la presente, regulan las materias laborales",
    supuesto := fun s => s.hayLeyesLaborales, conducta := fun s => s.leyesRecogidas },
  { id := "n2", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "ordenándolas en títulos separados, uno por ley",
    supuesto := fun s => s.hayLeyesLaborales,
    conducta := fun s => s.ordenadasEnTitulosSeparados && s.unaLeyPorTitulo },
  { id := "n3", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "con numeración correlativa",
    supuesto := fun s => s.hayLeyesLaborales, conducta := fun s => s.numeracionCorrelativa },
  { id := "n4", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "respetando íntegramente su texto literal",
    supuesto := fun s => s.hayLeyesLaborales, conducta := fun s => s.textoLiteralRespetado },
  { id := "n5", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "se incorporarán sucesiva y periódicamente a dicho Código de Trabajo todas las disposiciones generales laborales",
    supuesto := fun s => s.hayDisposicionesGenerales,
    conducta := fun s => s.disposicionesIncorporadas && (!L.sucesivaYPediodica || s.incorporacionPeriodica) },
  { id := "n6", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "mediante el procedimiento que se fije por el Gobierno en cuanto a la técnica de incorporación, según el rango de las normas incorporadas",
    supuesto := fun s => s.hayDisposicionesGenerales && s.disposicionesIncorporadas,
    conducta := fun s => (!L.procedimientoGubernamental || s.procedimientoFijado) }
]

-- ref: ET art. 1 y ss. (leyes que regulan las materias laborales)
-- NO FORMALIZADO: «a propuesta del Ministerio de Empleo y Seguridad Social» es un
-- mecanismo de procedimiento, no una condición de hecho que active la obligación.
-- NO FORMALIZADO: «según el rango de las normas incorporadas» se incluye en el texto
-- de n6 pero no se modela como conducta separada por falta de término abierto asociado.

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Todas las obligaciones del primer párrafo cumplidas: conforme en toda lectura. -/
example : veredictoConforme { hayLeyesLaborales := true, leyesRecogidas := true, ordenadasEnTitulosSeparados := true, unaLeyPorTitulo := true, numeracionCorrelativa := true, textoLiteralRespetado := true } = .robusto := by decide +kernel

/-- El Gobierno no ha recogido las leyes: infracción en toda lectura. -/
example : veredictoConforme { hayLeyesLaborales := true, leyesRecogidas := false, ordenadasEnTitulosSeparados := true, unaLeyPorTitulo := true, numeracionCorrelativa := true, textoLiteralRespetado := true } = .contradictorio := by decide +kernel

/-- Sin numeración correlativa: infracción en toda lectura. -/
example : veredictoConforme { hayLeyesLaborales := true, leyesRecogidas := true, ordenadasEnTitulosSeparados := true, unaLeyPorTitulo := true, numeracionCorrelativa := false, textoLiteralRespetado := true } = .contradictorio := by decide +kernel

/-- No hay disposiciones generales que incorporar: las normas del segundo párrafo no aplican. -/
example : veredictoConforme { hayLeyesLaborales := false, hayDisposicionesGenerales := false } = .robusto := by decide +kernel

/-- Incorporación completa y periódica, con procedimiento fijado: conforme en toda lectura. -/
example : veredictoConforme { hayLeyesLaborales := false, hayDisposicionesGenerales := true, disposicionesIncorporadas := true, incorporacionPeriodica := true, procedimientoFijado := true } = .robusto := by decide +kernel

/-- Incorporación no periódica y sin procedimiento fijado: el veredicto depende de cómo
se lean «sucesiva y periódicamente» y «el procedimiento que se fije por el Gobierno». -/
example : veredictoConforme { hayLeyesLaborales := false, hayDisposicionesGenerales := true, disposicionesIncorporadas := true, incorporacionPeriodica := false, procedimientoFijado := false } = .interpretativo := by decide +kernel

/-- Disposiciones generales no incorporadas: n5 se infringe en toda lectura. -/
example : veredictoConforme { hayLeyesLaborales := false, hayDisposicionesGenerales := true, disposicionesIncorporadas := false } = .contradictorio := by decide +kernel

end ET.Daoctava
