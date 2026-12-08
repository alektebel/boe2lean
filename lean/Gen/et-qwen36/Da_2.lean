import LexBOE
/-!
# ET disposición adicional vigesimotercera — Presunción de laboralidad en el ámbito de
las plataformas digitales de reparto

Modelado:
* La presunción de laboralidad se modela como un efecto automático (modalidad `efecto`):
  se produce cuando concurren los hechos del supuesto.
* «de forma directa, indirecta o implícita» es un término abierto: un `Bool` de `Lectura`
  que cuantifica sobre si la gestión algorítmica constituye por sí misma el ejercicio de
  las facultades empresariales de organización, dirección y control.
* La salvedad del art. 1.3 ET («Esta presunción no afecta…») se modela como excepción de
  la presunción; el contenido del art. 1.3 no se formaliza, sólo se toma como hecho que la
  actividad quede comprendida en él.
* ref: ET art. 8.1, ET art. 1.3
-/

namespace ET.Da_2
open LexBOE

/-- Hechos de una situación de reparto por plataforma digital. -/
structure Caso where
  serviciosRetribuidos : Bool := true
  -- «reparto o distribución de cualquier producto de consumo o mercancía»
  repartoODistribucion : Bool := true
  -- «gestión algorítmica del servicio o de las condiciones de trabajo»
  gestionAlgoritmica : Bool := true
  plataformaDigital : Bool := true
  -- la empleadora ejerce las facultades de organización, dirección y control
  ejerceFacultades : Bool := false
  -- la actividad queda comprendida en lo previsto en el ET art. 1.3
  comprendidaEnArt13 : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «de forma directa, indirecta o implícita»: ¿la gestión algorítmica del servicio o de
  las condiciones de trabajo constituye por sí misma el ejercicio de las facultades
  empresariales de organización, dirección y control? -/
  algoritmiaEjerceFacultades : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- ref: ET art. 8.1
  { id := "n1", modalidad := .efecto,
    texto := "se presume incluida en el ámbito de esta ley la actividad",
    supuesto := fun s => s.serviciosRetribuidos && s.repartoODistribucion &&
      s.plataformaDigital && s.gestionAlgoritmica &&
      (s.ejerceFacultades || L.algoritmiaEjerceFacultades),
    conducta := fun _ => true },
  -- La salvedad está marcada en el texto («no afecta a»). El contenido del art. 1.3 ET no
  -- se formaliza: sólo se toma como hecho `comprendidaEnArt13`.
  -- ref: ET art. 1.3
  { id := "n2", modalidad := .definicion, excepcionDe := ["n1"],
    texto := "Esta presunción no afecta a lo previsto en el artículo 1.3 de la presente norma.",
    supuesto := fun s => s.comprendidaEnArt13, conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Reparto retribuido por plataforma, con gestión algorítmica y control empresarial:
la presunción de laboralidad opera en toda lectura. -/
example : veredictoEfecto "n1" { ejerceFacultades := true } = .robusto := by decide +kernel

/-- Sin ejercicio acreditado de facultades, sólo gestión algorítmica: la presunción
depende de leer «de forma directa, indirecta o implícita» como incluyente de la algoritmia. -/
example : veredictoEfecto "n1" { ejerceFacultades := false } = .interpretativo := by decide +kernel

/-- Actividad comprendida en el art. 1.3 ET: la salvedad bloquea la presunción en toda
lectura. -/
example : veredictoEfecto "n1" { ejerceFacultades := true, comprendidaEnArt13 := true }
  = .contradictorio := by decide +kernel

/-- Sin plataforma digital no hay presunción, en ninguna lectura. -/
example : veredictoEfecto "n1" { plataformaDigital := false } = .contradictorio := by decide +kernel

/-- Sin gestión algorítmica del servicio o de las condiciones de trabajo, tampoco. -/
example : veredictoEfecto "n1" { gestionAlgoritmica := false } = .contradictorio := by decide +kernel

end ET.Da_2
