import LexBOE
/-!
# ET art. 9 — Validez del contrato

Modelado:
* La nulidad total (`contratoNulo`) y la nulidad parcial (`parteNula`) son hechos distintos.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A9
open LexBOE

/-- Hechos de una situación de validez del contrato. -/
structure Caso where
  parteNula : Bool := false
  contratoNulo : Bool := false
  condicionesEspecialesEnParteNoValida : Bool := false
  instanciaDeParte : Bool := false
  declaraNulidad : Bool := false
  pronunciamientoRealizado : Bool := false
  pronunciamientoSobreSubsistencia : Bool := false
  trabajoPrestado : Bool := false
  remuneracionExigida : Bool := false
  discriminacionSalarialSexo : Bool := false
  trabajoIgualValor : Bool := false
  retribucionCorrespondientePagada : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.1 «los preceptos jurídicos adecuados»: ¿qué preceptos completan la parte válida? -/
  preceptosAdecuados : Bool
  /-- a1.3 «el debido pronunciamiento»: ¿se exige un pronunciamiento específico sobre la
  subsistencia o supresión, o basta una mención genérica? -/
  debidoExigePronunciamientoEspecifico : Bool
  /-- a3.1 «igual o de igual valor»: ¿el derecho alcanza al trabajo de igual valor
  (no idéntico) o sólo al idéntico? -/
  igualValorAlcanzaIgualValor : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1.1
  { id := "1.n1", modalidad := .efecto,
    texto := "este permanecerá válido en lo restante",
    supuesto := fun s => s.parteNula,
    conducta := fun _ => true },
  -- ref: ET art. 3.1
  { id := "1.n2", modalidad := .definicion,
    texto := "se entenderá completado con los preceptos jurídicos adecuados",
    supuesto := fun s => s.parteNula,
    conducta := fun _ => L.preceptosAdecuados },
  { id := "1.n3", modalidad := .obligacion, destinatario := "el órgano de la jurisdicción social",
    texto := "hará el debido pronunciamiento sobre la subsistencia o supresión en todo o en parte de dichas condiciones o retribuciones",
    supuesto := fun s => s.condicionesEspecialesEnParteNoValida && s.instanciaDeParte && s.declaraNulidad,
    conducta := fun s => s.pronunciamientoRealizado &&
      (!L.debidoExigePronunciamientoEspecifico || s.pronunciamientoSobreSubsistencia) },
  -- a2
  { id := "2.n1", modalidad := .permiso, destinatario := "el trabajador",
    texto := "el trabajador podrá exigir, por el trabajo que ya hubiese prestado, la remuneración consiguiente a un contrato válido",
    supuesto := fun s => s.contratoNulo && s.trabajoPrestado,
    conducta := fun s => s.remuneracionExigida },
  -- a3
  { id := "3.n1", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tendrá derecho a la retribución correspondiente al trabajo igual o de igual valor",
    supuesto := fun s => s.contratoNulo && s.discriminacionSalarialSexo && s.trabajoIgualValor &&
      L.igualValorAlcanzaIgualValor,
    conducta := fun s => s.retribucionCorrespondientePagada }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoInfraccion (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

/-- Nulidad parcial: el resto del contrato permanece válido en toda lectura. -/
example : veredictoEfecto "1.n1" { parteNula := true } = .robusto := by decide +kernel

/-- El órgano no hace pronunciamiento específico: la infracción depende de si «el debido
pronunciamiento» exige especificidad. -/
example : veredictoInfraccion "1.n3"
    { condicionesEspecialesEnParteNoValida := true, instanciaDeParte := true,
      declaraNulidad := true, pronunciamientoRealizado := true,
      pronunciamientoSobreSubsistencia := false } = .interpretativo := by decide +kernel

/-- Pronunciamiento específico realizado: conforme en toda lectura. -/
example : veredictoConforme
    { condicionesEspecialesEnParteNoValida := true, instanciaDeParte := true,
      declaraNulidad := true, pronunciamientoRealizado := true,
      pronunciamientoSobreSubsistencia := true } = .robusto := by decide +kernel

/-- Contrato no nulo: la facultad de exigir remuneración no llega a aplicarse. -/
example : veredictoAplica "2.n1" { contratoNulo := false, trabajoPrestado := true } = .contradictorio := by decide +kernel

/-- Contrato nulo con trabajo prestado: la facultad se aplica en toda lectura. -/
example : veredictoAplica "2.n1" { contratoNulo := true, trabajoPrestado := true } = .robusto := by decide +kernel

/-- Contrato nulo sin trabajo prestado: la facultad no aplica. -/
example : veredictoAplica "2.n1" { contratoNulo := true, trabajoPrestado := false } = .contradictorio := by decide +kernel

/-- Nulidad por discriminación salarial y trabajo de igual valor no retribuido: la
existencia del derecho depende de la lectura de «igual o de igual valor». -/
example : veredictoInfraccion "3.n1"
    { contratoNulo := true, discriminacionSalarialSexo := true,
      trabajoIgualValor := true, retribucionCorrespondientePagada := false }
    = .interpretativo := by decide +kernel

/-- Retribución correspondiente pagada: conforme en toda lectura. -/
example : veredictoConforme
    { contratoNulo := true, discriminacionSalarialSexo := true,
      trabajoIgualValor := true, retribucionCorrespondientePagada := true }
    = .robusto := by decide +kernel

/-- Sin discriminación salarial: el derecho del apartado 3 no llega a aplicarse. -/
example : veredictoConforme
    { contratoNulo := true, discriminacionSalarialSexo := false,
      trabajoIgualValor := true, retribucionCorrespondientePagada := false }
    = .robusto := by decide +kernel

end ET.A9
