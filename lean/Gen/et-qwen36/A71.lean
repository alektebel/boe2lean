import LexBOE
/-!
# ET art. 71 — Elección para el comité de empresa

Modelado:
* Un único término abierto: «que se adapte a dicha composición» (a1.2). Los veredictos
  cuantifican sobre él.
* Los porcentajes (5 %, 60 %) se modelan con aritmética entera sobre `Nat`.
* Las reglas sobre cocientes con fracción (a1) se codifican con bandas `Bool` porque el
  reparto proporcional concreto no es decidible sin los datos del censo.
-/

namespace ET.A71
open LexBOE

/-- Hechos de una situación electoral del comité de empresa. -/
structure Caso where
  -- a1
  trabajadores : Nat := 0
  convenioNuevoColegio : Bool := false
  censoEnDosColegios : Bool := true
  normasAdaptadas : Bool := false
  puestosRepartidosProporcionalmente : Bool := false
  cocientesConFracciones : Bool := false
  adjudicacionFraccionaria : Bool := false
  fraccionesIguales : Bool := false
  adjudicacionPorSorteo : Bool := false
  -- a2a
  electorVotaUnaSolaLista : Bool := true
  nombresEnLista : Nat := 0
  puestosACubrir : Nat := 0
  renunciaCandidato : Bool := false
  siglasEnLista : Bool := false
  -- a2b
  votosLista : Nat := 0
  votosValidos : Nat := 0
  listaObtieneRepresentantes : Bool := false
  puestosAtribuidosProporcionalmente : Bool := false
  puestosSobrantes : Bool := false
  mayorResto : Bool := false
  -- a2c
  elegidosPorOrden : Bool := false
  -- a3
  inobservancia : Bool := false
  anulabilidad : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.2 «un nuevo colegio que se adapte a dicha composición»: ¿el nuevo colegio se adapta
  a la composición profesional del sector de actividad productiva o de la empresa? -/
  nuevoColegioAdaptado : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "el censo de electores y elegibles se distribuirá en dos colegios",
    supuesto := fun s => s.trabajadores > 50,
    conducta := fun s => s.censoEnDosColegios },
  { id := "1.n2", modalidad := .permiso, destinatario := "convenio colectivo",
    texto := "podrá establecerse un nuevo colegio que se adapte a dicha composición",
    supuesto := fun s => s.convenioNuevoColegio && L.nuevoColegioAdaptado,
    conducta := fun _ => true },
  { id := "1.n3", modalidad := .obligacion,
    texto := "las normas electorales de este título se adaptarán a dicho número de colegios",
    supuesto := fun s => s.convenioNuevoColegio && L.nuevoColegioAdaptado,
    conducta := fun s => s.normasAdaptadas },
  { id := "1.n4", modalidad := .obligacion,
    texto := "Los puestos del comité serán repartidos proporcionalmente en cada empresa",
    supuesto := fun _ => true,
    conducta := fun s => s.puestosRepartidosProporcionalmente },
  { id := "1.n5", modalidad := .obligacion,
    texto := "se adjudicará la unidad fraccionaria al grupo al que correspondería la fracción más alta",
    supuesto := fun s => s.cocientesConFracciones && !s.fraccionesIguales,
    conducta := fun s => s.adjudicacionFraccionaria },
  { id := "1.n6", modalidad := .obligacion,
    texto := "la adjudicación será por sorteo",
    supuesto := fun s => s.fraccionesIguales,
    conducta := fun s => s.adjudicacionPorSorteo },
  -- a2
  { id := "2.n1", modalidad := .obligacion,
    texto := "la elección se ajustará a las siguientes reglas",
    supuesto := fun _ => true,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .permiso, destinatario := "Cada elector",
    texto := "podrá dar su voto a una sola de las listas presentadas",
    supuesto := fun _ => true,
    conducta := fun s => s.electorVotaUnaSolaLista },
  { id := "2.n3", modalidad := .obligacion,
    texto := "Estas listas deberán contener, como mínimo, tantos nombres como puestos a cubrir",
    supuesto := fun _ => true,
    conducta := fun s => s.nombresEnLista ≥ s.puestosACubrir },
  -- «No obstante, la renuncia … no implicará la suspensión … ni la anulación … siempre y
  -- cuando la lista afectada permanezca con un número de candidatos, al menos, del sesenta
  -- por ciento de los puestos a cubrir»: excepciona la regla del mínimo de nombres (2.n3).
  { id := "2.n4", modalidad := .efecto, excepcionDe := ["2.n3"],
    texto := "no implicará la suspensión del proceso electoral ni la anulación de dicha candidatura",
    supuesto := fun s => s.renunciaCandidato && s.nombresEnLista * 100 ≥ 60 * s.puestosACubrir,
    conducta := fun _ => true },
  { id := "2.n5", modalidad := .obligacion,
    texto := "En cada lista deberán figurar las siglas del sindicato o grupo de trabajadores que la presenten",
    supuesto := fun _ => true,
    conducta := fun s => s.siglasEnLista },
  { id := "2.n6", modalidad := .prohibicion,
    texto := "No tendrán derecho a la atribución de representantes en el comité de empresa",
    supuesto := fun s => s.votosLista * 100 < 5 * s.votosValidos,
    conducta := fun s => s.listaObtieneRepresentantes },
  { id := "2.n7", modalidad := .efecto,
    texto := "se atribuirá a cada lista el número de puestos que le corresponda",
    supuesto := fun _ => true,
    conducta := fun s => s.puestosAtribuidosProporcionalmente },
  { id := "2.n8", modalidad := .efecto,
    texto := "se atribuirán a la lista o listas que tengan un mayor resto de votos",
    supuesto := fun s => s.puestosSobrantes,
    conducta := fun s => s.mayorResto },
  { id := "2.n9", modalidad := .efecto,
    texto := "resultarán elegidos los candidatos por el orden en que figuren en la candidatura",
    supuesto := fun _ => true,
    conducta := fun s => s.elegidosPorOrden },
  -- a3
  { id := "3.n1", modalidad := .nulidad,
    texto := "determinará la anulabilidad de la elección del candidato o candidatos afectados",
    supuesto := fun s => s.inobservancia,
    conducta := fun s => s.anulabilidad }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Empresa de más de 50 trabajadores sin distribuir el censo en dos colegios: infracción
en toda lectura (el término abierto no afecta a 1.n1). -/
example : veredictoConforme
    { trabajadores := 60, censoEnDosColegios := false,
      puestosRepartidosProporcionalmente := true, siglasEnLista := true }
    = .contradictorio := by decide +kernel

/-- Empresa de más de 50 trabajadores con censo en dos colegios y demás reglas cumplidas:
conforme en toda lectura. -/
example : veredictoConforme
    { trabajadores := 60, censoEnDosColegios := true,
      puestosRepartidosProporcionalmente := true, siglasEnLista := true }
    = .robusto := by decide +kernel

/-- Convenio que establece un nuevo colegio sin adaptar las normas: si el nuevo colegio
«se adapta a dicha composición» (término abierto), 1.n3 se infringe; si no, 1.n3 no aplica
y la situación es conforme. Veredicto dependiente de la interpretación. -/
example : veredictoConforme
    { trabajadores := 60, censoEnDosColegios := true, convenioNuevoColegio := true,
      normasAdaptadas := false, puestosRepartidosProporcionalmente := true,
      siglasEnLista := true }
    = .interpretativo := by decide +kernel

/-- Lista con menos nombres que puestos a cubrir, sin renuncia: 2.n3 se infringe en toda
lectura. -/
example : veredictoConforme
    { nombresEnLista := 0, puestosACubrir := 5,
      siglasEnLista := true, puestosRepartidosProporcionalmente := true }
    = .contradictorio := by decide +kernel

/-- Lista con tantos nombres como puestos a cubrir: conforme en toda lectura. -/
example : veredictoConforme
    { nombresEnLista := 5, puestosACubrir := 5,
      siglasEnLista := true, puestosRepartidosProporcionalmente := true }
    = .robusto := by decide +kernel

/-- Renuncia de candidato con la lista al 60 % de los puestos (3 de 5): se produce el
efecto de no anulación (2.n4), que excepciona a 2.n3. -/
example : veredictoEfecto "2.n4"
    { renunciaCandidato := true, nombresEnLista := 3, puestosACubrir := 5,
      siglasEnLista := true, puestosRepartidosProporcionalmente := true }
    = .robusto := by decide +kernel

/-- Inobservancia de las reglas con anulabilidad: se produce la anulabilidad (3.n1). -/
example : veredictoEfecto "3.n1"
    { inobservancia := true, anulabilidad := true }
    = .robusto := by decide +kernel

/-- Inobservancia sin anulabilidad: el efecto no se produce en ninguna lectura. -/
example : veredictoEfecto "3.n1"
    { inobservancia := true, anulabilidad := false }
    = .contradictorio := by decide +kernel

/-- Sin inobservancia: el efecto no se produce en ninguna lectura. -/
example : veredictoEfecto "3.n1"
    { inobservancia := false, anulabilidad := true }
    = .contradictorio := by decide +kernel

end ET.A71
