import LexBOE
/-!
# ET art. 21 — Pacto de no concurrencia y de permanencia en la empresa

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 365 días (aproximación del formalizador).
* Cada término abierto («causas objetivas», «efectivo interés», «adecuada», «cierto tiempo»)
  es un `Bool` de `Lectura`; los veredictos cuantifican sobre él.
-/

namespace ET.A21
open LexBOE

def mes : Nat := 30
def anio : Nat := 365

/-- Hechos de una situación de pacto de no concurrencia / permanencia. -/
structure Caso where
  -- a1
  serviciosAOtrasEmpresas : Bool := false
  prohibeTrabajoExterno : Bool := false
  tratoDesfavorable : Bool := false
  pactoPlenaDedicacion : Bool := false
  compensacionPlenaDedicacion : Bool := false
  -- a2
  pactoNoCompetencia : Bool := false
  tecnico : Bool := false
  duracionPacto : Nat := 0            -- días
  interesIndustrialOComercial : Bool := false
  compensacionEconomicoSatisfecha : Bool := false
  -- a3
  rescindeAcuerdo : Bool := false
  preavisoEscrito : Bool := false
  preavisoDias : Nat := 0
  -- a4
  especializacionFinanciada : Bool := false
  pactoPermanencia : Bool := false
  duracionPermanencia : Nat := 0      -- días
  pactoPorEscrito : Bool := false
  abandonoAntesPlazo : Bool := false
  indemnizacionPagada : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «basadas en causas objetivas, como la salud y la seguridad…»: ¿la causa alegada
  es una causa objetiva? -/
  causasObjetivas : Bool
  /-- a2.a «un efectivo interés industrial o comercial»: ¿el interés es efectivo? -/
  interesEfectivo : Bool
  /-- a2.b «una compensación económica adecuada»: ¿la compensación es adecuada? -/
  compensacionAdecuada : Bool
  /-- a4 «durante cierto tiempo»: ¿el plazo pactado es un «cierto tiempo»? -/
  ciertoTiempo : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .prohibicion, destinatario := "La empresa",
    texto := "La empresa no podrá prohibir ni limitar la prestación de servicios para otras empresas por parte de las personas trabajadoras",
    supuesto := fun _ => true, conducta := fun s => s.prohibeTrabajoExterno },
  { id := "1.n2", modalidad := .prohibicion, destinatario := "la empresa",
    texto := "sin que en ningún caso puedan sufrir un trato desfavorable por dicha situación",
    supuesto := fun s => s.serviciosAOtrasEmpresas, conducta := fun s => s.tratoDesfavorable },
  { id := "1.n3", modalidad := .permiso, excepcionDe := ["1.n1"],
    texto := "Solo cabrán restricciones por incompatibilidad basadas en causas objetivas",
    supuesto := fun s => s.prohibeTrabajoExterno && L.causasObjetivas,
    conducta := fun s => s.prohibeTrabajoExterno },
  { id := "1.n4", modalidad := .definicion, excepcionDe := ["1.n1"],
    texto := "Lo anterior se entenderá sin perjuicio de un pacto de plena dedicación mediante compensación económica",
    supuesto := fun s => s.pactoPlenaDedicacion && s.compensacionPlenaDedicacion,
    conducta := fun _ => true },
  -- a2
  { id := "2.n1", modalidad := .prohibicion,
    texto := "no podrá tener una duración superior a dos años para los técnicos",
    supuesto := fun s => s.pactoNoCompetencia && s.tecnico,
    conducta := fun s => s.duracionPacto > 2 * anio },
  { id := "2.n2", modalidad := .prohibicion,
    texto := "de seis meses para los demás trabajadores",
    supuesto := fun s => s.pactoNoCompetencia && !s.tecnico,
    conducta := fun s => s.duracionPacto > 6 * mes },
  { id := "2.n3", modalidad := .nulidad,
    texto := "solo será válido si concurren los requisitos siguientes",
    supuesto := fun s => s.pactoNoCompetencia &&
      !((s.interesIndustrialOComercial && L.interesEfectivo) &&
        (s.compensacionEconomicoSatisfecha && L.compensacionAdecuada)),
    conducta := fun s => s.pactoNoCompetencia },
  -- a3
  { id := "3.n1", modalidad := .permiso, destinatario := "el trabajador",
    texto := "el trabajador podrá rescindir el acuerdo y recuperar su libertad de trabajo en otro empleo",
    supuesto := fun s => s.compensacionPlenaDedicacion,
    conducta := fun s => s.rescindeAcuerdo },
  { id := "3.n2", modalidad := .obligacion, destinatario := "el trabajador",
    texto := "comunicándolo por escrito al empresario con un preaviso de treinta días",
    supuesto := fun s => s.compensacionPlenaDedicacion && s.rescindeAcuerdo,
    conducta := fun s => s.preavisoEscrito && (s.preavisoDias ≥ 30) },
  { id := "3.n3", modalidad := .efecto,
    texto := "perdiéndose en este caso la compensación económica u otros derechos vinculados a la plena dedicación",
    supuesto := fun s => s.compensacionPlenaDedicacion && s.rescindeAcuerdo,
    conducta := fun _ => true },
  -- a4
  { id := "4.n1", modalidad := .permiso, destinatario := "ambos",
    texto := "podrá pactarse entre ambos la permanencia en dicha empresa durante cierto tiempo",
    supuesto := fun s => s.especializacionFinanciada && L.ciertoTiempo,
    conducta := fun s => s.pactoPermanencia },
  { id := "4.n2", modalidad := .prohibicion,
    texto := "El acuerdo no será de duración superior a dos años",
    supuesto := fun s => s.pactoPermanencia,
    conducta := fun s => s.duracionPermanencia > 2 * anio },
  { id := "4.n3", modalidad := .obligacion,
    texto := "se formalizará siempre por escrito",
    supuesto := fun s => s.pactoPermanencia,
    conducta := fun s => s.pactoPorEscrito },
  { id := "4.n4", modalidad := .derecho, destinatario := "el empresario",
    texto := "el empresario tendrá derecho a una indemnización de daños y perjuicios",
    supuesto := fun s => s.abandonoAntesPlazo,
    conducta := fun s => s.indemnizacionPagada }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Prohíbe trabajar para otras empresas sin causa objetiva alegada: la infracción
depende de si la causa «es objetiva». -/
example : veredictoConforme { prohibeTrabajoExterno := true } = .interpretativo := by decide +kernel

/-- Trato desfavorable por trabajar para otras empresas: infracción en toda lectura. -/
example : veredictoConforme { serviciosAOtrasEmpresas := true, tratoDesfavorable := true } = .contradictorio := by decide +kernel

/-- Pacto de plena dedicación con compensación: exceptúa la prohibición (n4). -/
example : veredictoConforme
    { prohibeTrabajoExterno := true, pactoPlenaDedicacion := true,
      compensacionPlenaDedicacion := true } = .robusto := by decide +kernel

/-- Pacto de no competencia de técnico a 3 años: excede el máximo, infracción. -/
example : veredictoConforme
    { pactoNoCompetencia := true, tecnico := true, duracionPacto := 3 * anio }
    = .contradictorio := by decide +kernel

/-- Pacto de técnico a 2 años exactos con requisitos materiales: conforme. -/
example : veredictoConforme
    { pactoNoCompetencia := true, tecnico := true, duracionPacto := 2 * anio,
      interesIndustrialOComercial := true, compensacionEconomicoSatisfecha := true }
    = .robusto := by decide +kernel

/-- La nulidad del pacto de no competencia depende de si el interés es «efectivo» y la
compensación «adecuada». -/
example : veredictoEfecto "2.n3"
    { pactoNoCompetencia := true, interesIndustrialOComercial := true,
      compensacionEconomicoSatisfecha := true } = .interpretativo := by decide +kernel

/-- Rescisión de la plena dedicación con preaviso escrito de 30 días: conforme. -/
example : veredictoConforme
    { compensacionPlenaDedicacion := true, rescindeAcuerdo := true,
      preavisoEscrito := true, preavisoDias := 30 } = .robusto := by decide +kernel

/-- Rescisión sin comunicación escrita: infringe la obligación de preaviso. -/
example : veredictoConforme
    { compensacionPlenaDedicacion := true, rescindeAcuerdo := true,
      preavisoEscrito := false } = .contradictorio := by decide +kernel

/-- La pérdida de la compensación por rescisión se produce en toda lectura. -/
example : veredictoEfecto "3.n3"
    { compensacionPlenaDedicacion := true, rescindeAcuerdo := true } = .robusto := by decide +kernel

/-- Permanencia de un año, por escrito: conforme. -/
example : veredictoConforme
    { pactoPermanencia := true, duracionPermanencia := anio, pactoPorEscrito := true }
    = .robusto := by decide +kernel

/-- Permanencia de 3 años: excede el máximo de dos años. -/
example : veredictoConforme
    { pactoPermanencia := true, duracionPermanencia := 3 * anio } = .contradictorio := by decide +kernel

/-- Abandono antes del plazo sin indemnización: lesiona el derecho del empresario. -/
example : veredictoConforme
    { abandonoAntesPlazo := true, indemnizacionPagada := false } = .contradictorio := by decide +kernel

end ET.A21
