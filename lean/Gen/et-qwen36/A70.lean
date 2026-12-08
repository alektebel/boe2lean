import LexBOE
/-!
# ET art. 70 — Votación para delegados

Modelado:
* La antigüedad en la empresa se mide en días.
* «Resultarán elegidos los que obtengan el mayor número de votos» es ambiguo cuando hay
  empate en cabeza: un `Bool` de `Lectura` cuantifica sobre las dos lecturas posibles.
* El «número máximo» de la primera frase es un límite: se modela como prohibición de
  excederlo, pues una modalidad `permiso` nunca se infringiría en este framework.
-/

namespace ET.A70
open LexBOE

/-- Hechos de una situación de votación para delegados de personal. -/
structure Caso where
  eleccionDelegados : Bool := true    -- «En la elección para delegados de personal»
  puestosACubrir : Nat := 1           -- puestos a cubrir entre los candidatos proclamados
  votosDados : Nat := 0               -- aspirantes a los que un elector da su voto
  votosAspirante : Nat := 0           -- votos obtenidos por el aspirante considerado
  maxVotosResto : Nat := 0            -- mayor número de votos de los demás candidatos
  empate : Bool := false              -- «En caso de empate»
  antiguedadAspirante : Nat := 0      -- días de antigüedad en la empresa del aspirante
  antiguedadCompetidor : Nat := 0     -- días de antigüedad de los demás empatados
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «Resultarán elegidos los que obtengan el mayor número de votos»: ¿el aspirante empatado
  en cabeza también «obtiene el mayor número de votos» (true), o sólo lo obtiene quien
  vence a todos los demás (false)? -/
  mayorIncluyeEmpate : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun mayorIncluyeEmpate => ⟨mayorIncluyeEmpate⟩

def normas (L : Lectura) : Normas Caso := [
  -- «un número máximo de aspirantes equivalente al de puestos a cubrir» es un límite:
  -- se modela como prohibición de excederlo (conducta = «da voto a más de los puestos»).
  { id := "0.n1", modalidad := .prohibicion, destinatario := "cada elector",
    texto := "cada elector podrá dar su voto a un número máximo de aspirantes equivalente al de puestos a cubrir entre los candidatos proclamados",
    supuesto := fun s => s.eleccionDelegados,
    conducta := fun s => s.votosDados > s.puestosACubrir },
  { id := "0.n2", modalidad := .efecto,
    texto := "Resultarán elegidos los que obtengan el mayor número de votos",
    supuesto := fun s => s.eleccionDelegados &&
      (if L.mayorIncluyeEmpate then s.votosAspirante ≥ s.maxVotosResto
       else s.votosAspirante > s.maxVotosResto),
    conducta := fun _ => true },
  { id := "0.n3", modalidad := .efecto,
    texto := "En caso de empate, resultará elegido el trabajador de mayor antigüedad en la empresa",
    supuesto := fun s => s.eleccionDelegados && s.empate,
    conducta := fun s => s.antiguedadAspirante > s.antiguedadCompetidor }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Un elector vota a más aspirantes que puestos a cubrir: infracción en toda lectura. -/
example : veredictoConforme { puestosACubrir := 1, votosDados := 2 } = .contradictorio := by decide +kernel

/-- Vota exactamente al número de puestos: conforme en toda lectura. -/
example : veredictoConforme { puestosACubrir := 3, votosDados := 3 } = .robusto := by decide +kernel

/-- Fuera del contexto electoral, el límite no se aplica. -/
example : veredictoConforme { eleccionDelegados := false, puestosACubrir := 1, votosDados := 5 } = .robusto := by decide +kernel

/-- Aspirante con más votos que todos: siempre resultará elegido (0.n2). -/
example : veredictoEfecto "0.n2" { votosAspirante := 10, maxVotosResto := 5 } = .robusto := by decide +kernel

/-- Empate en cabeza: depende de si «el mayor número de votos» incluye el empate. -/
example : veredictoEfecto "0.n2" { votosAspirante := 8, maxVotosResto := 8 } = .interpretativo := by decide +kernel

/-- Empate resuelto por antigüedad: el más antiguo resultará elegido (0.n3). -/
example : veredictoEfecto "0.n3" { empate := true, antiguedadAspirante := 300, antiguedadCompetidor := 100 } = .robusto := by decide +kernel

/-- Empate con menor antigüedad: no se produce el efecto 0.n3 en ninguna lectura. -/
example : veredictoEfecto "0.n3" { empate := true, antiguedadAspirante := 100, antiguedadCompetidor := 300 } = .contradictorio := by decide +kernel

/-- Sin empate no hay desempate por antigüedad: 0.n3 no se produce. -/
example : veredictoEfecto "0.n3" { empate := false } = .contradictorio := by decide +kernel

end ET.A70
