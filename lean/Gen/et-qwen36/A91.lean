import LexBOE
/-!
# ET art. 91 — Aplicación e interpretación del convenio colectivo

Modelado:
* No hay duraciones ni cuantías; los hechos son procesales.
* Término abierto: la ambigüedad de «No obstante lo establecido en el apartado anterior»
  (¿el apartado 2 excepciona la obligación del apartado 1?).
* Referencias a los arts. 83.2 y 3, 87, 88 y 89: no se formalizan (ver comentarios).
-/

namespace ET.A91
open LexBOE

/-- Hechos de una situación de aplicación e interpretación del convenio colectivo. -/
structure Caso where
  -- a91.1
  cuestionDerivada : Bool := false
  comisionParitariaResuelve : Bool := false
  jurisdiccionSocialCompetente : Bool := false
  -- a91.2
  convenioColectivoOAcuerdo83 : Bool := false  -- convenio colectivo o acuerdo del art. 83.2 y 3
  procedimientosEstablecidos : Bool := false
  acuerdoMediacion : Bool := false
  laudoArbitral : Bool := false
  legitimacionTienen : Bool := false
  susceptibleImpugnacion : Bool := false
  requisitosNoObservados : Bool := false
  laudoResolvioPuntosNoSometidos : Bool := false
  recursoCabe : Bool := false
  -- a91.3
  conflictoColectivoInterpretacionAplicacion : Bool := false
  comisionIntervienePrevio : Bool := false
  -- a91.4
  resolucionComisionParitaria : Bool := false
  -- a91.5
  controversiaIndividual : Bool := false
  partesSeSometenExpresamente : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a91.2 «No obstante lo establecido en el apartado anterior»: ¿los procedimientos de
  mediación y arbitraje que se pueden establecer en el convenio (a91.2) excepcionan la
  obligación del a91.1 de que las cuestiones correspondan a la comisión paritaria? -/
  apartado2ExcepcionaApartado1 : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a91.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "la comisión paritaria de los mismos",
    texto := "el conocimiento y resolución de las cuestiones derivadas de la aplicación e interpretación de los convenios colectivos corresponderá a la comisión paritaria de los mismos",
    supuesto := fun s => s.cuestionDerivada, conducta := fun s => s.comisionParitariaResuelve },
  -- Excepción explícita: «Sin perjuicio de las competencias legalmente atribuidas a la jurisdicción social»
  { id := "1.n2", modalidad := .permiso, excepcionDe := ["1.n1"],
    texto := "Sin perjuicio de las competencias legalmente atribuidas a la jurisdicción social",
    supuesto := fun s => s.jurisdiccionSocialCompetente, conducta := fun _ => true },
  -- a91.2
  -- ref: ET art. 83.2 y 3
  { id := "2.n1", modalidad := .permiso, excepcionDe := ["1.n1"],
    texto := "se podrán establecer procedimientos, como la mediación y el arbitraje, para la solución de las controversias colectivas derivadas de la aplicación e interpretación de los convenios colectivos",
    supuesto := fun s => s.convenioColectivoOAcuerdo83 && s.procedimientosEstablecidos && L.apartado2ExcepcionaApartado1,
    conducta := fun _ => true },
  -- ref: ET arts. 87, 88 y 89
  { id := "2.n2", modalidad := .efecto,
    texto := "tendrán la misma eficacia jurídica y tramitación que los convenios colectivos regulados en esta ley",
    supuesto := fun s => (s.acuerdoMediacion || s.laudoArbitral) && s.legitimacionTienen,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .permiso,
    texto := "serán susceptibles de impugnación por los motivos y conforme a los procedimientos previstos para los convenios colectivos",
    supuesto := fun s => s.acuerdoMediacion || s.laudoArbitral,
    conducta := fun s => s.susceptibleImpugnacion },
  { id := "2.n4", modalidad := .permiso,
    texto := "Específicamente cabrá el recurso contra el laudo arbitral",
    supuesto := fun s => s.laudoArbitral && (s.requisitosNoObservados || s.laudoResolvioPuntosNoSometidos),
    conducta := fun s => s.recursoCabe },
  -- a91.3
  { id := "3.n1", modalidad := .obligacion, destinatario := "la comisión paritaria del mismo",
    texto := "deberá intervenir la comisión paritaria del mismo con carácter previo al planteamiento formal del conflicto en el ámbito de los procedimientos no judiciales a que se refiere el apartado anterior o ante el órgano judicial competente",
    supuesto := fun s => s.conflictoColectivoInterpretacionAplicacion,
    conducta := fun s => s.comisionIntervienePrevio },
  -- a91.4
  { id := "4.n1", modalidad := .efecto,
    texto := "Las resoluciones de la comisión paritaria sobre interpretación o aplicación del convenio tendrán la misma eficacia jurídica y tramitación que los convenios colectivos regulados en esta ley",
    supuesto := fun s => s.resolucionComisionParitaria,
    conducta := fun _ => true },
  -- a91.5
  { id := "5.n1", modalidad := .efecto,
    texto := "serán, asimismo, de aplicación en las controversias de carácter individual",
    supuesto := fun s => s.controversiaIndividual && s.partesSeSometenExpresamente,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Cuestión derivada que la comisión paritaria no resuelve: infracción en toda lectura. -/
example : veredictoConforme { cuestionDerivada := true, comisionParitariaResuelve := false }
  = .contradictorio := by decide +kernel

/-- Cuestión derivada resuelta por la comisión paritaria: conforme. -/
example : veredictoConforme { cuestionDerivada := true, comisionParitariaResuelve := true }
  = .robusto := by decide +kernel

/-- La jurisdicción social es competente: la excepción «sin perjuicio» deja conforme el caso. -/
example : veredictoConforme
    { cuestionDerivada := true, comisionParitariaResuelve := false, jurisdiccionSocialCompetente := true }
    = .robusto := by decide +kernel

/-- «No obstante lo establecido en el apartado anterior»: si el convenio prevé mediación o
arbitraje, ¿cede la comisión paritaria? Depende de la lectura. -/
example : veredictoConforme
    { cuestionDerivada := true, comisionParitariaResuelve := false,
      convenioColectivoOAcuerdo83 := true, procedimientosEstablecidos := true }
    = .interpretativo := by decide +kernel

/-- Acuerdo de mediación con legitimación: el efecto «misma eficacia jurídica» se produce. -/
example : veredictoEfecto "2.n2" { acuerdoMediacion := true, legitimacionTienen := true }
  = .robusto := by decide +kernel

/-- Acuerdo de mediación sin legitimación: el efecto no se produce en ninguna lectura. -/
example : veredictoEfecto "2.n2" { acuerdoMediacion := true } = .contradictorio := by decide +kernel

/-- Conflicto colectivo sin intervención previa de la comisión paritaria: infracción. -/
example : veredictoConforme
    { conflictoColectivoInterpretacionAplicacion := true, comisionIntervienePrevio := false }
    = .contradictorio := by decide +kernel

/-- Conflicto colectivo con intervención previa: conforme. -/
example : veredictoConforme
    { conflictoColectivoInterpretacionAplicacion := true, comisionIntervienePrevio := true }
    = .robusto := by decide +kernel

/-- Sin conflicto colectivo, la obligación del apartado 3 no aplica: conforme. -/
example : veredictoConforme
    { conflictoColectivoInterpretacionAplicacion := false, comisionIntervienePrevio := false }
    = .robusto := by decide +kernel

/-- Resolución de la comisión paritaria: el efecto «misma eficacia jurídica» se produce. -/
example : veredictoEfecto "4.n1" { resolucionComisionParitaria := true } = .robusto := by decide +kernel

/-- Sin resolución de la comisión paritaria, el efecto del apartado 4 no se produce. -/
example : veredictoEfecto "4.n1" { resolucionComisionParitaria := false } = .contradictorio := by decide +kernel

/-- Un efecto jurídico no infringe ninguna norma: el caso es conforme. -/
example : veredictoConforme { resolucionComisionParitaria := true } = .robusto := by decide +kernel

/-- Controversia individual con sometimiento expreso: los procedimientos se aplican. -/
example : veredictoEfecto "5.n1"
    { controversiaIndividual := true, partesSeSometenExpresamente := true }
    = .robusto := by decide +kernel

/-- Controversia individual sin sometimiento expreso: el efecto no se produce. -/
example : veredictoEfecto "5.n1" { controversiaIndividual := true, partesSeSometenExpresamente := false }
  = .contradictorio := by decide +kernel

/-- Sin controversia individual, el apartado 5 no aplica: el efecto no se produce. -/
example : veredictoEfecto "5.n1"
    { controversiaIndividual := false, partesSeSometenExpresamente := true }
    = .contradictorio := by decide +kernel

end ET.A91
