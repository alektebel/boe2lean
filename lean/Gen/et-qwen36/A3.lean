import LexBOE
/-!
# ET art. 3 — Fuentes de la relación laboral

Modelado:
* Cada término abierto («lo más favorable», «apreciado en su conjunto», «los mínimos de
  derecho necesario») es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las reglas de los apartados 1.a), 1.b), 1.d) y 2 son declarativas/definicionales; se
  formalizan como `definicion` o `obligacion` según el texto, sin efecto infractor directo.
-/

namespace ET.A3
open LexBOE

/-- Hechos de una situación relativa a las fuentes de la relación laboral. -/
structure Caso where
  -- a1
  hayNormasLegales : Bool := true
  hayConvenio : Bool := true
  hayContrato : Bool := true
  hayUsos : Bool := true
  objetoLicitio : Bool := true
  condicionesPerjuicio : Bool := false   -- condiciones menos favorables o contrarias
  -- a2
  seRespetaJerarquia : Bool := true
  hayReglamento : Bool := true
  reglamentoDesarrolla : Bool := true
  reglamentoCondicionesDistintas : Bool := false
  -- a3
  conflictoEntreNormas : Bool := false
  seAplicaLoMasFavorable : Bool := false
  seRespetaMinimos : Bool := true
  -- a4
  enDefectoDeDisposiciones : Bool := false
  recepcionExpresa : Bool := false
  -- a5
  derechosDerechoNecesario : Bool := false
  derechosIndisponiblesConvenio : Bool := false
  disponeDerechos : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a3 «la aplicación de lo más favorable»: ¿procede aplicar lo más favorable? -/
  loMasFavorable : Bool
  /-- a3 «apreciado en su conjunto»: ¿la comparación se hace en conjunto (true) o
  concepto a concepto (false)? -/
  apreciacionConjunto : Bool
  /-- a3 «los mínimos de derecho necesario»: ¿se consideran mínimos indisponibles? -/
  minimosDerechoNecesario : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .definicion,
    texto := "Por las disposiciones legales y reglamentarias del Estado.",
    supuesto := fun s => s.hayNormasLegales, conducta := fun s => s.hayNormasLegales },
  { id := "1.n2", modalidad := .definicion,
    texto := "Por los convenios colectivos.",
    supuesto := fun s => s.hayConvenio, conducta := fun s => s.hayConvenio },
  { id := "1.n3", modalidad := .definicion,
    texto := "Por la voluntad de las partes, manifestada en el contrato de trabajo",
    supuesto := fun s => s.hayContrato, conducta := fun s => s.hayContrato },
  { id := "1.n4", modalidad := .obligacion,
    texto := "siendo su objeto lícito",
    supuesto := fun s => s.hayContrato, conducta := fun s => s.objetoLicitio },
  { id := "1.n5", modalidad := .prohibicion,
    texto := "sin que en ningún caso puedan establecerse en perjuicio del trabajador condiciones menos favorables o contrarias a las disposiciones legales y convenios colectivos antes expresados",
    supuesto := fun s => s.hayContrato, conducta := fun s => s.condicionesPerjuicio },
  { id := "1.n6", modalidad := .definicion,
    texto := "Por los usos y costumbres locales y profesionales.",
    supuesto := fun s => s.hayUsos, conducta := fun s => s.hayUsos },
  -- a2
  { id := "2.n1", modalidad := .obligacion,
    texto := "Las disposiciones legales y reglamentarias se aplicarán con sujeción estricta al principio de jerarquía normativa",
    supuesto := fun s => s.hayNormasLegales, conducta := fun s => s.seRespetaJerarquia },
  { id := "2.n2", modalidad := .obligacion,
    texto := "Las disposiciones reglamentarias desarrollarán los preceptos que establecen las normas de rango superior",
    supuesto := fun s => s.hayReglamento, conducta := fun s => s.reglamentoDesarrolla },
  { id := "2.n3", modalidad := .prohibicion,
    texto := "no podrán establecer condiciones de trabajo distintas a las establecidas por las leyes a desarrollar",
    supuesto := fun s => s.hayReglamento, conducta := fun s => s.reglamentoCondicionesDistintas },
  -- a3
  { id := "3.n1", modalidad := .efecto,
    texto := "se resolverán mediante la aplicación de lo más favorable para el trabajador apreciado en su conjunto",
    supuesto := fun s => s.conflictoEntreNormas && L.loMasFavorable,
    conducta := fun s => s.seAplicaLoMasFavorable && L.apreciacionConjunto },
  { id := "3.n2", modalidad := .obligacion,
    texto := "deberán respetar en todo caso los mínimos de derecho necesario",
    supuesto := fun s => s.conflictoEntreNormas && L.minimosDerechoNecesario,
    conducta := fun s => s.seRespetaMinimos },
  -- a4
  { id := "4.n1", modalidad := .efecto,
    texto := "Los usos y costumbres solo se aplicarán en defecto de disposiciones legales, convencionales o contractuales",
    supuesto := fun s => s.hayUsos && s.enDefectoDeDisposiciones,
    conducta := fun _ => true },
  { id := "4.n2", modalidad := .efecto, excepcionDe := ["4.n1"],
    texto := "a no ser que cuenten con una recepción o remisión expresa",
    supuesto := fun s => s.hayUsos && s.recepcionExpresa,
    conducta := fun _ => true },
  -- a5
  { id := "5.n1", modalidad := .prohibicion,
    texto := "Los trabajadores no podrán disponer válidamente, antes o después de su adquisición, de los derechos que tengan reconocidos por disposiciones legales de derecho necesario.",
    supuesto := fun s => s.derechosDerechoNecesario,
    conducta := fun s => s.disponeDerechos },
  { id := "5.n2", modalidad := .prohibicion,
    texto := "Tampoco podrán disponer válidamente de los derechos reconocidos como indisponibles por convenio colectivo.",
    supuesto := fun s => s.derechosIndisponiblesConvenio,
    conducta := fun s => s.disponeDerechos }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Contrato con objeto lícito y sin condiciones lesivas: conforme en toda lectura. -/
example : veredictoConforme { hayContrato := true, objetoLicitio := true, condicionesPerjuicio := false } = .robusto := by decide +kernel

/-- Contrato con objeto ilícito: infracción de 1.n4 en toda lectura. -/
example : veredictoConforme { hayContrato := true, objetoLicitio := false } = .contradictorio := by decide +kernel

/-- Contrato con condiciones en perjuicio del trabajador: infracción de 1.n5. -/
example : veredictoConforme { hayContrato := true, condicionesPerjuicio := true } = .contradictorio := by decide +kernel

/-- Sin contrato: conforme. -/
example : veredictoConforme { hayContrato := false } = .robusto := by decide +kernel

/-- Aplicación sin sujeción a la jerarquía normativa: infracción de 2.n1. -/
example : veredictoConforme { seRespetaJerarquia := false } = .contradictorio := by decide +kernel

/-- Reglamento que establece condiciones distintas a la ley: infracción de 2.n3. -/
example : veredictoConforme { reglamentoCondicionesDistintas := true } = .contradictorio := by decide +kernel

/-- Reglamento que no desarrolla los preceptos superiores: infracción de 2.n2. -/
example : veredictoConforme { reglamentoDesarrolla := false } = .contradictorio := by decide +kernel

/-- Situación conforme por defecto. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- Conflicto entre normas con aplicación de lo más favorable: el efecto depende de la lectura. -/
example : veredictoEfecto "3.n1" { conflictoEntreNormas := true, seAplicaLoMasFavorable := true } = .interpretativo := by decide +kernel

/-- Conflicto sin respeto a los mínimos: la infracción depende de si se consideran mínimos de derecho necesario. -/
example : veredictoConforme { conflictoEntreNormas := true, seRespetaMinimos := false } = .interpretativo := by decide +kernel

/-- Sin conflicto entre normas: conforme. -/
example : veredictoConforme { conflictoEntreNormas := false } = .robusto := by decide +kernel

/-- Usos en defecto de disposiciones, sin recepción: se aplica el uso (4.n1). -/
example : veredictoEfecto "4.n1" { enDefectoDeDisposiciones := true, recepcionExpresa := false } = .robusto := by decide +kernel

/-- Usos con recepción expresa, sin defecto: se aplica el uso (4.n2). -/
example : veredictoEfecto "4.n2" { enDefectoDeDisposiciones := false, recepcionExpresa := true } = .robusto := by decide +kernel

/-- Usos en defecto y con recepción: la excepción 4.n2 bloquea 4.n1. -/
example : veredictoEfecto "4.n1" { enDefectoDeDisposiciones := true, recepcionExpresa := true } = .contradictorio := by decide +kernel

/-- Usos sin defecto ni recepción: no se aplica el uso. -/
example : veredictoEfecto "4.n1" { enDefectoDeDisposiciones := false, recepcionExpresa := false } = .contradictorio := by decide +kernel

/-- Disponer de derechos de derecho necesario: infracción de 5.n1. -/
example : veredictoConforme { derechosDerechoNecesario := true, disponeDerechos := true } = .contradictorio := by decide +kernel

/-- Disponer de derechos indisponibles por convenio: infracción de 5.n2. -/
example : veredictoConforme { derechosIndisponiblesConvenio := true, disponeDerechos := true } = .contradictorio := by decide +kernel

/-- No disponer de derechos: conforme. -/
example : veredictoConforme { disponeDerechos := false } = .robusto := by decide +kernel

/-- Disponer de derechos no protegidos por ninguna de las dos prohibiciones: conforme. -/
example : veredictoConforme { disponeDerechos := true, derechosDerechoNecesario := false, derechosIndisponiblesConvenio := false } = .robusto := by decide +kernel

end ET.A3
