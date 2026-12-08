import LexBOE
/-!
# ET art. 69 — Elección

Modelado:
* Duraciones en días; «mes» = 30 días.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las definiciones de elector y elegible (a69.2) se modelan como `definicion`: el supuesto
  codifica las condiciones y la conducta es `true`; sólo se comprueba su aplicación.
* Las remisiones a otras normas («disposiciones de desarrollo de esta ley», «el párrafo
  anterior», «convenio colectivo») no se formalizan (regla 6); se comentan.
-/

namespace ET.A69
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de elección de delegados de personal y comité de empresa. -/
structure Caso where
  -- a69.1
  hayElecciones : Bool := true
  sufragioPersonalDirectoLibreSecreto : Bool := true
  sufragioPorCorreo : Bool := false
  -- a69.2
  edad : Nat := 18                       -- años
  antiguedad : Nat := 0                  -- días
  esExtranjero : Bool := false
  convenioPactaPlazoInferior : Bool := false
  plazoConvenio : Nat := 0               -- días
  -- a69.3
  sindicatoPresenta : Bool := false
  sindicatoLegalmenteConstituido : Bool := true
  coalicionPresenta : Bool := false
  sindicatosEnCoalicion : Nat := 2
  denominacionConcreta : Bool := true
  trabajadorPresenta : Bool := false
  firmasAval : Nat := 0
  puestosACubrir : Nat := 1
  firmasDeMismoCentro : Bool := true
  resultadosACoalicion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a69.1 «que podrá emitirse por correo en la forma que establezcan las disposiciones de
  desarrollo de esta ley»: ¿el voto por correo se ajusta a la forma establecida? -/
  correoConFormaLegal : Bool
  /-- a69.2 «salvo en aquellas actividades en que, por movilidad de personal, se pacte en
  convenio colectivo un plazo inferior»: ¿hay movilidad de personal? -/
  movilidadPersonal : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- a69.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "todos los trabajadores",
    texto := "se elegirán por todos los trabajadores mediante sufragio personal, directo, libre y secreto",
    supuesto := fun s => s.hayElecciones,
    conducta := fun s => s.sufragioPersonalDirectoLibreSecreto },
  -- ref: «en la forma que establezcan las disposiciones de desarrollo de esta ley»
  -- (remisión a norma distinta; sólo se formaliza el permiso, no su contenido).
  { id := "1.n2", modalidad := .permiso,
    texto := "que podrá emitirse por correo en la forma que establezcan las disposiciones de desarrollo de esta ley",
    supuesto := fun s => s.sufragioPorCorreo && L.correoConFormaLegal,
    conducta := fun s => s.sufragioPorCorreo },
  -- a69.2
  { id := "2.n1", modalidad := .definicion,
    texto := "Serán electores todos los trabajadores de la empresa o centro de trabajo mayores de dieciséis años y con una antigüedad en la empresa de, al menos, un mes",
    supuesto := fun s => s.edad >= 16 && s.antiguedad >= mes,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .definicion,
    texto := "elegibles los trabajadores que tengan dieciocho años cumplidos y una antigüedad en la empresa de, al menos, seis meses",
    supuesto := fun s => s.edad >= 18 && s.antiguedad >= 6 * mes,
    conducta := fun _ => true },
  -- Excepción al plazo de seis meses de 2.n2; el límite mínimo de tres meses acota el convenio.
  { id := "2.n3", modalidad := .definicion, excepcionDe := ["2.n2"],
    texto := "salvo en aquellas actividades en que, por movilidad de personal, se pacte en convenio colectivo un plazo inferior, con el límite mínimo de tres meses de antigüedad",
    supuesto := fun s => s.convenioPactaPlazoInferior && s.plazoConvenio >= 3 * mes &&
      s.edad >= 18 && s.antiguedad >= s.plazoConvenio && L.movilidadPersonal,
    conducta := fun _ => true },
  -- ref: «las condiciones a que se refiere el párrafo anterior» (2.n1 y 2.n2).
  { id := "2.n4", modalidad := .permiso, destinatario := "Los trabajadores extranjeros",
    texto := "Los trabajadores extranjeros podrán ser electores y elegibles cuando reúnan las condiciones a que se refiere el párrafo anterior",
    supuesto := fun s => s.esExtranjero &&
      ((s.edad >= 16 && s.antiguedad >= mes) || (s.edad >= 18 && s.antiguedad >= 6 * mes)),
    conducta := fun _ => true },
  -- a69.3
  { id := "3.n1", modalidad := .permiso, destinatario := "los sindicatos de trabajadores legalmente constituidos",
    texto := "Se podrán presentar candidatos para las elecciones de delegados de personal y miembros del comité de empresa por los sindicatos de trabajadores legalmente constituidos",
    supuesto := fun s => s.sindicatoPresenta && s.sindicatoLegalmenteConstituido,
    conducta := fun s => s.sindicatoPresenta },
  { id := "3.n2", modalidad := .permiso, destinatario := "las coaliciones formadas por dos o más de ellos",
    texto := "o por las coaliciones formadas por dos o más de ellos",
    supuesto := fun s => s.coalicionPresenta && s.sindicatosEnCoalicion >= 2,
    conducta := fun s => s.coalicionPresenta },
  { id := "3.n3", modalidad := .obligacion, destinatario := "las coaliciones",
    texto := "que deberán tener una denominación concreta",
    supuesto := fun s => s.coalicionPresenta,
    conducta := fun s => s.denominacionConcreta },
  { id := "3.n4", modalidad := .efecto,
    texto := "atribuyéndose sus resultados a la coalición",
    supuesto := fun s => s.coalicionPresenta,
    conducta := fun s => s.resultadosACoalicion },
  { id := "3.n5", modalidad := .permiso, destinatario := "los trabajadores",
    texto := "Igualmente podrán presentarse los trabajadores que avalen su candidatura con un número de firmas de electores de su mismo centro y colegio, en su caso, equivalente al menos a tres veces el número de puestos a cubrir",
    supuesto := fun s => s.trabajadorPresenta && s.firmasDeMismoCentro &&
      s.firmasAval >= 3 * s.puestosACubrir,
    conducta := fun s => s.trabajadorPresenta }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

/-! ## Casos de prueba -/

-- a69.1
example : veredictoConforme { sufragioPersonalDirectoLibreSecreto := false } = .contradictorio := by decide +kernel
example : veredictoConforme { sufragioPersonalDirectoLibreSecreto := true } = .robusto := by decide +kernel
example : veredictoConforme { sufragioPorCorreo := true } = .robusto := by decide +kernel
example : veredictoAplica "1.n2" { sufragioPorCorreo := true } = .interpretativo := by decide +kernel
example : veredictoAplica "1.n2" { sufragioPorCorreo := false } = .contradictorio := by decide +kernel

-- a69.2
example : veredictoAplica "2.n1" { edad := 17, antiguedad := 2 * mes } = .robusto := by decide +kernel
example : veredictoAplica "2.n1" { edad := 15, antiguedad := 12 * mes } = .contradictorio := by decide +kernel
example : veredictoAplica "2.n2" { edad := 18, antiguedad := 6 * mes } = .robusto := by decide +kernel
example : veredictoAplica "2.n2" { edad := 18, antiguedad := 4 * mes } = .contradictorio := by decide +kernel
example : veredictoAplica "2.n3" { edad := 18, antiguedad := 4 * mes, convenioPactaPlazoInferior := true, plazoConvenio := 3 * mes } = .interpretativo := by decide +kernel
example : veredictoAplica "2.n3" { edad := 18, antiguedad := 4 * mes, convenioPactaPlazoInferior := true, plazoConvenio := 2 * mes } = .contradictorio := by decide +kernel
example : veredictoAplica "2.n4" { esExtranjero := true, edad := 17, antiguedad := 2 * mes } = .robusto := by decide +kernel

-- a69.3
example : veredictoConforme { coalicionPresenta := true, denominacionConcreta := false } = .contradictorio := by decide +kernel
example : veredictoConforme { coalicionPresenta := true, denominacionConcreta := true } = .robusto := by decide +kernel
example : veredictoEfecto "3.n4" { coalicionPresenta := true, resultadosACoalicion := true } = .robusto := by decide +kernel
example : veredictoAplica "3.n1" { sindicatoPresenta := true, sindicatoLegalmenteConstituido := false } = .contradictorio := by decide +kernel
example : veredictoAplica "3.n5" { trabajadorPresenta := true, firmasAval := 2, puestosACubrir := 1 } = .contradictorio := by decide +kernel
example : veredictoAplica "3.n5" { trabajadorPresenta := true, firmasAval := 3, puestosACubrir := 1 } = .robusto := by decide +kernel

end ET.A69
