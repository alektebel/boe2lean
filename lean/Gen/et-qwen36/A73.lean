import LexBOE
/-!
# ET art. 73 — Mesa electoral

Modelado:
* a73.1: se exige una mesa por cada colegio por cada 250 trabajadores electores «o
  fracción» (redondeo hacia arriba).
* a73.3: «Este último actuará de secretario» se trata como obligación del vocal de menor
  edad (texto prescriptivo), no como mera definición.
* Único término abierto: «en su caso» (a73.5), ambiguo sobre a qué candidaturas procede
  el nombramiento de interventor; se cuantifica sobre él.
* El criterio de orden de los suplentes («en el orden indicado de antigüedad o edad») no
  se descompone en hechos decidibles: sólo se modela que existan suplentes designados.
-/

namespace ET.A73
open LexBOE

/-- «doscientos cincuenta trabajadores electores o fracción» (a73.1). -/
def electoresPorMesa : Nat := 250

/-- Hechos de una situación de mesa electoral. -/
structure Caso where
  -- a73.1
  procesoElectoral : Bool := true
  colegios : Nat := 1
  electoresPorColegio : Nat := 0
  mesasConstituidas : Nat := 0
  -- a73.2
  mesaConstituida : Bool := true
  vigilaProceso : Bool := false
  presideVotacion : Bool := false
  realizaEscrutinio : Bool := false
  levantaActa : Bool := false
  hayReclamacion : Bool := false
  resuelveReclamacion : Bool := false
  -- a73.3
  presidenteEsMasAntiguedad : Bool := false
  vocalesMayorYMenorEdad : Bool := false
  menorEdadActuaSecretario : Bool := false
  suplentesDesignados : Bool := false
  -- a73.4
  componenteEsCandidato : Bool := false
  haySuplente : Bool := false
  suplenteSustituye : Bool := false
  -- a73.5
  hayCandidatura : Bool := false
  interventorNombrado : Bool := false
  representanteDesignado : Bool := false
  deriving Repr

/-- Mesas exigidas: una por colegio por cada 250 electores o fracción (techo). -/
def mesasRequeridas (s : Caso) : Nat :=
  s.colegios * ((s.electoresPorColegio + electoresPorMesa - 1) / electoresPorMesa)

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a73.5 «Cada candidato o candidatura, en su caso, podrá nombrar un interventor por
  mesa»: ¿procede el nombramiento («en su caso») para esta candidatura? -/
  enSuCaso : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun enSuCaso => ⟨enSuCaso⟩

def normas (L : Lectura) : Normas Caso := [
  -- a73.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "la empresa o centro de trabajo",
    texto := "se constituirá una mesa por cada colegio de doscientos cincuenta trabajadores electores o fracción",
    supuesto := fun s => s.procesoElectoral,
    conducta := fun s => s.mesasConstituidas ≥ mesasRequeridas s },
  -- a73.2
  { id := "2.n1", modalidad := .obligacion, destinatario := "La mesa",
    texto := "vigilar todo el proceso electoral",
    supuesto := fun s => s.mesaConstituida, conducta := fun s => s.vigilaProceso },
  { id := "2.n2", modalidad := .obligacion, destinatario := "La mesa",
    texto := "presidir la votación",
    supuesto := fun s => s.mesaConstituida, conducta := fun s => s.presideVotacion },
  { id := "2.n3", modalidad := .obligacion, destinatario := "La mesa",
    texto := "realizar el escrutinio",
    supuesto := fun s => s.mesaConstituida, conducta := fun s => s.realizaEscrutinio },
  { id := "2.n4", modalidad := .obligacion, destinatario := "La mesa",
    texto := "levantar el acta correspondiente",
    supuesto := fun s => s.mesaConstituida, conducta := fun s => s.levantaActa },
  { id := "2.n5", modalidad := .obligacion, destinatario := "La mesa",
    texto := "resolver cualquier reclamación que se presente",
    supuesto := fun s => s.mesaConstituida && s.hayReclamacion,
    conducta := fun s => s.resuelveReclamacion },
  -- a73.3
  { id := "3.n1", modalidad := .definicion,
    texto := "La mesa estará formada por el presidente, que será el trabajador de más antigüedad en la empresa, y dos vocales, que serán los electores de mayor y menor edad",
    supuesto := fun s => s.mesaConstituida,
    conducta := fun s => s.presidenteEsMasAntiguedad && s.vocalesMayorYMenorEdad },
  -- «Este último actuará de secretario»: prescriptivo, obligación del vocal de menor edad.
  { id := "3.n2", modalidad := .obligacion, destinatario := "el vocal elector de menor edad",
    texto := "Este último actuará de secretario",
    supuesto := fun s => s.mesaConstituida,
    conducta := fun s => s.menorEdadActuaSecretario },
  -- El orden de los suplentes no se descompone: sólo se exige que haya suplentes.
  { id := "3.n3", modalidad := .obligacion,
    texto := "Se designarán suplentes a aquellos trabajadores que sigan a los titulares de la mesa en el orden indicado de antigüedad o edad",
    supuesto := fun s => s.mesaConstituida, conducta := fun s => s.suplentesDesignados },
  -- a73.4
  { id := "4.n1", modalidad := .prohibicion, destinatario := "los componentes de la mesa",
    texto := "Ninguno de los componentes de la mesa podrá ser candidato",
    supuesto := fun s => s.mesaConstituida, conducta := fun s => s.componenteEsCandidato },
  { id := "4.n2", modalidad := .efecto,
    texto := "de serlo, le sustituirá en ella su suplente",
    supuesto := fun s => s.componenteEsCandidato && s.haySuplente,
    conducta := fun s => s.suplenteSustituye },
  -- a73.5
  { id := "5.n1", modalidad := .permiso, destinatario := "Cada candidato o candidatura",
    texto := "podrá nombrar un interventor por mesa",
    supuesto := fun s => s.hayCandidatura && L.enSuCaso,
    conducta := fun s => s.interventorNombrado },
  { id := "5.n2", modalidad := .permiso, destinatario := "el empresario",
    texto := "el empresario podrá designar un representante suyo que asista a la votación y al escrutinio",
    supuesto := fun s => s.procesoElectoral, conducta := fun s => s.representanteDesignado }
]

/-- Situación plenamente conforme, usada como base de los casos de prueba. -/
def casoConforme : Caso :=
  { procesoElectoral := true, colegios := 1, electoresPorColegio := 250, mesasConstituidas := 1,
    mesaConstituida := true,
    vigilaProceso := true, presideVotacion := true, realizaEscrutinio := true, levantaActa := true,
    hayReclamacion := true, resuelveReclamacion := true,
    presidenteEsMasAntiguedad := true, vocalesMayorYMenorEdad := true,
    menorEdadActuaSecretario := true, suplentesDesignados := true,
    componenteEsCandidato := false, haySuplente := false, suplenteSustituye := false,
    hayCandidatura := false, interventorNombrado := false, representanteDesignado := false }

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L =>
    match (normas L).find? (fun n => n.id == id) with
    | some n => aplica (normas L) n s
    | none => false

/-! ## Casos de prueba -/

-- a73.1
/-- 300 electores por colegio exigen 2 mesas; con 1 hay infracción en toda lectura. -/
example : veredictoConforme { casoConforme with electoresPorColegio := 300, mesasConstituidas := 1 } = .contradictorio := by decide +kernel

/-- 251 electores: la «fracción» exige una segunda mesa; con 1, infracción. -/
example : veredictoConforme { casoConforme with electoresPorColegio := 251, mesasConstituidas := 1 } = .contradictorio := by decide +kernel

/-- Dos colegios de 250: 2 mesas bastan; conforme. -/
example : veredictoConforme { casoConforme with colegios := 2, electoresPorColegio := 250, mesasConstituidas := 2 } = .robusto := by decide +kernel

-- a73.2
/-- Reclamación presentada y no resuelta: infracción. -/
example : veredictoConforme { casoConforme with resuelveReclamacion := false } = .contradictorio := by decide +kernel

/-- Acta no levantada: infracción. -/
example : veredictoConforme { casoConforme with levantaActa := false } = .contradictorio := by decide +kernel

/-- Sin reclamación, la mesa no está obligada a resolver: conforme. -/
example : veredictoConforme { casoConforme with hayReclamacion := false } = .robusto := by decide +kernel

-- a73.3
/-- El vocal de menor edad no actúa de secretario: infracción. -/
example : veredictoConforme { casoConforme with menorEdadActuaSecretario := false } = .contradictorio := by decide +kernel

/-- Sin suplentes designados: infracción. -/
example : veredictoConforme { casoConforme with suplentesDesignados := false } = .contradictorio := by decide +kernel

/-- La composición de la mesa es una definición: no infringe aunque el presidente no sea el
de más antigüedad. -/
example : veredictoConforme { casoConforme with presidenteEsMasAntiguedad := false } = .robusto := by decide +kernel

-- a73.4
/-- Componente de la mesa que es candidato: la prohibición se infringe. -/
example : veredictoConforme { casoConforme with componenteEsCandidato := true } = .contradictorio := by decide +kernel

/-- Componente candidato con suplente que sí sustituye: se produce el efecto. -/
example : veredictoEfecto "4.n2" { casoConforme with componenteEsCandidato := true, haySuplente := true, suplenteSustituye := true } = .robusto := by decide +kernel

/-- Sin suplente, el efecto de sustitución no se produce en ninguna lectura. -/
example : veredictoEfecto "4.n2" { casoConforme with componenteEsCandidato := true, suplenteSustituye := true } = .contradictorio := by decide +kernel

-- a73.5
/-- Los permisos nunca infringen, ni se ejercen ni se nombran interventores. -/
example : veredictoConforme { casoConforme with interventorNombrado := true, representanteDesignado := true } = .robusto := by decide +kernel

/-- Candidatura sin interventor: el permiso no se infringe. -/
example : veredictoConforme { casoConforme with hayCandidatura := true } = .robusto := by decide +kernel

/-- «en su caso»: el permiso de interventor aplica en una lectura y no en otra. -/
example : veredictoAplica "5.n1" { casoConforme with hayCandidatura := true } = .interpretativo := by decide +kernel

end ET.A73
