import LexBOE
/-!
# ET Disposición final segunda — Desarrollo reglamentario

Modelado:
* El artículo no contiene duraciones ni cuantías: `Caso` sólo lleva hechos Bool.
* Cada término abierto («que sean precisas», «que considere oportunas», «sea relevante»,
  «una acusada dispersión», «hagan aconsejable su inclusión», «el contenido básico») es un
  `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las normas se dirigen al Gobierno (poder político), no a sujetos del derecho del trabajo;
  el marco deóntico de LexBOE no lo impide.
-/

namespace ET.Dfsegunda
open LexBOE

/-- Hechos de una situación de desarrollo reglamentario. -/
structure Caso where
  -- apartado 1
  /-- La ley está pendiente de desarrollo reglamentario. -/
  desarrolloPendiente : Bool := true
  /-- El Gobierno ha dictado disposiciones. -/
  disposicionesDictadas : Bool := false
  -- apartado 2
  /-- El Gobierno ha realizado las consultas previas. -/
  consultasRealizadas : Bool := false
  /-- Hay un número elevado de trabajadores no fijos en el sector. -/
  numerososNoFijos : Bool := false
  /-- Hay trabajadores menores de dieciocho años en el sector. -/
  relevantesMenores : Bool := false
  movilidadPermanente : Bool := false
  dispersion : Bool := false
  desplazamientosLocalidad : Bool := false
  otrasCircunstancias : Bool := false
  /-- El Gobierno ha dictado las normas de aplicación del título II. -/
  normasDictadas : Bool := false
  /-- Las normas respetan el contenido básico de los procedimientos de representación. -/
  contenidoBasicoRespetado : Bool := true
  /-- Las normas respetan además el contenido procedimental del título II. -/
  contenidoProcedimentalRespetado : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «las disposiciones que sean precisas para el desarrollo de esta ley»:
  ¿son precisas las que se dictan? -/
  disposicionesPrecisas : Bool
  /-- a2 «previas las consultas que considere oportunas»: ¿las consultas son oportunas? -/
  consultasOportunas : Bool
  /-- a2 «sea relevante el número de trabajadores no fijos» -/
  relevanteNoFijos : Bool
  /-- a2 «una acusada dispersión»: ¿la dispersión es «acusada»? -/
  acusadaDispersion : Bool
  /-- a2 «otras circunstancias que hagan aconsejable su inclusión en el ámbito de
  aplicación del título II citado» -/
  aconsejableInclusion : Bool
  /-- a2 «el contenido básico de esos procedimientos de representación en la empresa»:
  ¿se lee en sentido estricto (sólo lo básico, false) o amplio (también lo procedimental)? -/
  contenidoBasicoAmplo : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

/-- Sectores de actividad con número relevante de no fijos o de menores de dieciocho años. -/
def sectorRelevante (s : Caso) (L : Lectura) : Bool :=
  (s.numerososNoFijos && L.relevanteNoFijos) || s.relevantesMenores

/-- Colectivos con movilidad, dispersión o desplazamientos, y circunstancias aconsejables. -/
def colectivoRelevante (s : Caso) (L : Lectura) : Bool :=
  (s.movilidadPermanente || (s.dispersion && L.acusadaDispersion) || s.desplazamientosLocalidad) &&
    s.otrasCircunstancias && L.aconsejableInclusion

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "El Gobierno dictará las disposiciones que sean precisas para el desarrollo de esta ley",
    supuesto := fun s => s.desarrolloPendiente,
    conducta := fun s => s.disposicionesDictadas && L.disposicionesPrecisas },
  -- apartado 2
  -- ref: ET título II
  { id := "2.n1", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "previas las consultas que considere oportunas a las asociaciones empresariales y organizaciones sindicales",
    supuesto := fun s => sectorRelevante s L || colectivoRelevante s L,
    conducta := fun s => s.consultasRealizadas || !L.consultasOportunas },
  { id := "2.n2", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "dictará las normas necesarias para la aplicación del título II",
    supuesto := fun s => sectorRelevante s L || colectivoRelevante s L,
    conducta := fun s => s.normasDictadas },
  { id := "2.n3", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "dichas normas respetarán el contenido básico de esos procedimientos de representación en la empresa",
    supuesto := fun s => s.normasDictadas,
    conducta := fun s =>
      s.contenidoBasicoRespetado && (!L.contenidoBasicoAmplo || s.contenidoProcedimentalRespetado) }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoInfringida (nid : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains nid

/-- Apartado 1: el Gobierno dicta disposiciones, pero ¿son «las precisas»? -/
example : veredictoConforme { disposicionesDictadas := true } = .interpretativo := by decide +kernel

/-- Apartado 1: no dicta nada con la ley pendiente de desarrollo: infracción en toda lectura. -/
example : veredictoConforme { disposicionesDictadas := false } = .contradictorio := by decide +kernel

/-- Apartado 1: nada que desarrollar, luego nada que dictar: conforme en toda lectura. -/
example : veredictoConforme { desarrolloPendiente := false, disposicionesDictadas := false } = .robusto := by decide +kernel

/-- Apartado 1: dicta disposiciones sin desarrollo pendiente: conforme en toda lectura. -/
example : veredictoConforme { desarrolloPendiente := false, disposicionesDictadas := true } = .robusto := by decide +kernel

/-- Apartado 2: menores de dieciocho años, normas dictadas y consultas hechas: sólo queda
si «contenido básico» se lee en sentido estricto o amplio. -/
example : veredictoConforme
    { relevantesMenores := true, desarrolloPendiente := false,
      normasDictadas := true, consultasRealizadas := true }
    = .interpretativo := by decide +kernel

/-- Apartado 2: sin dictar normas, la obligación de dictarlas se incumple en toda lectura. -/
example : veredictoConforme
    { relevantesMenores := true, desarrolloPendiente := false, normasDictadas := false }
    = .contradictorio := by decide +kernel

/-- Apartado 2: no se hizo consulta previa; sólo se infringe si las consultas «son oportunas». -/
example : veredictoInfringida "2.n1"
    { relevantesMenores := true, desarrolloPendiente := false,
      normasDictadas := true, consultasRealizadas := false }
    = .interpretativo := by decide +kernel

/-- Apartado 2: colectivo con movilidad y desplazamientos; depende de que otras circunstancias
hagan «aconsejable» la inclusión. -/
example : veredictoInfringida "2.n2"
    { movilidadPermanente := true, desplazamientosLocalidad := true,
      otrasCircunstancias := true, desarrolloPendiente := false, normasDictadas := false }
    = .interpretativo := by decide +kernel

/-- Apartado 2: número de no fijos; depende de que sea «relevante». -/
example : veredictoInfringida "2.n2"
    { numerososNoFijos := true, desarrolloPendiente := false, normasDictadas := false }
    = .interpretativo := by decide +kernel

/-- Apartado 2: desplazamientos de localidad; depende de «aconsejable» y de «oportunas». -/
example : veredictoInfringida "2.n1"
    { desplazamientosLocalidad := true, otrasCircunstancias := true,
      desarrolloPendiente := false, normasDictadas := false, consultasRealizadas := false }
    = .interpretativo := by decide +kernel

end ET.Dfsegunda
