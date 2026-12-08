import LexBOE
/-!
# ET art. 74 — Funciones de la mesa

Modelado:
* Duraciones en días u horas, según las unidades del texto (no aparecen meses ni dinero).
* Cada término abierto («criterios de razonabilidad», «según lo aconsejen las
  circunstancias», «con la suficiente antelación») es un `Bool` de `Lectura`; los
  veredictos cuantifican sobre ellos.
* Las referencias a otros artículos (p. ej. el art. 66) no se formalizan; se comentan.
-/

namespace ET.A74
open LexBOE

/-- Hechos de una situación de proceso electoral (art. 74). -/
structure Caso where
  -- a1
  propositoComunicado : Bool := false
  trasladoDado : Bool := false
  diasTraslado : Nat := 0
  promotoresInformados : Bool := false
  actaConstitucion : Bool := false
  fechaIniciacionFijada : Bool := false
  -- a2
  eleccionesDelegados : Bool := false
  censoRemitido : Bool := false
  censoNormalizado : Bool := false
  censoPublicado : Bool := false
  numeroRepresentantesFijado : Bool := false
  fechaTopeFijada : Bool := false
  candidaturasProclamadas : Bool := false
  fechaVotacionSenalada : Bool := false
  actaEscrutinio : Bool := false
  diasActaEscrutinio : Nat := 0
  plazosSenalados : Bool := false
  diasConstitucionElecciones : Nat := 0
  centroHastaTreinta : Bool := false
  unSoloDelegado : Bool := false
  horasHastaVotacion : Nat := 0
  horaVotacionPublicada : Bool := false
  reclamacionPresentada : Bool := false
  reclamacionEnActa : Bool := false
  resolucionReclamacion : Bool := false
  -- a3
  eleccionesComite : Bool := false
  censoSolicitado : Bool := false
  mediosFacilitados : Bool := false
  listaConfeccionada : Bool := false
  listaPublicada : Bool := false
  horasExposicion : Nat := 0
  incidenciaReclamacion : Bool := false
  incidenciaResuelta : Bool := false
  listaDefinitivaPublicada : Bool := false
  horasListaDefinitiva : Nat := 0
  numeroMiembrosDeterminado : Bool := false
  candidaturasPresentadas : Bool := false
  proclamacionHecha : Bool := false
  reclamacionProclamacion : Bool := false
  reclamacionResueltaProclamacion : Bool := false
  diasProclamacionVotacion : Nat := 0
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «con criterios de razonabilidad»: ¿los plazos señalados son razonables? -/
  criteriosRazonabilidad : Bool
  /-- a2 «según lo aconsejen las circunstancias»: ¿así lo aconsejan? -/
  segunCircunstancias : Bool
  /-- a2 «con la suficiente antelación»: ¿la antelación es suficiente? -/
  antelacionSuficiente : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "dará traslado de la comunicación a los trabajadores que deban constituir la mesa, así como a los representantes de los trabajadores",
    supuesto := fun s => s.propositoComunicado,
    conducta := fun s => s.trasladoDado && s.diasTraslado ≤ 7 },
  { id := "1.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "poniéndolo simultáneamente en conocimiento de los promotores",
    supuesto := fun s => s.propositoComunicado, conducta := fun s => s.promotoresInformados },
  { id := "1.n3", modalidad := .efecto, destinatario := "La mesa electoral",
    texto := "La mesa electoral se constituirá formalmente, mediante acta otorgada al efecto",
    supuesto := fun s => s.propositoComunicado, conducta := fun s => s.actaConstitucion },
  { id := "1.n4", modalidad := .definicion,
    texto := "que será la fecha de iniciación del proceso electoral",
    supuesto := fun s => s.fechaIniciacionFijada, conducta := fun _ => true },
  -- a2. «La mesa electoral cumplirá las siguientes funciones» es un anuncio; las
  -- funciones se formalizan en 2.n3–2.n7.
  -- NO FORMALIZADO: anuncio introductorio de las funciones a)–e).
  { id := "2.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "el empresario, en el mismo término, remitirá a los componentes de la mesa electoral el censo laboral",
    supuesto := fun s => s.eleccionesDelegados, conducta := fun s => s.censoRemitido },
  { id := "2.n2", modalidad := .obligacion,
    texto := "el censo laboral, que se ajustará, a estos efectos, a modelo normalizado",
    supuesto := fun s => s.eleccionesDelegados && s.censoRemitido,
    conducta := fun s => s.censoNormalizado },
  { id := "2.n3", modalidad := .obligacion, destinatario := "La mesa electoral",
    texto := "Hará público entre los trabajadores el censo laboral con indicación de quiénes son electores",
    supuesto := fun s => s.eleccionesDelegados, conducta := fun s => s.censoPublicado },
  { id := "2.n4", modalidad := .obligacion, destinatario := "La mesa electoral",
    texto := "Fijará el número de representantes y la fecha tope para la presentación de candidaturas",
    supuesto := fun s => s.eleccionesDelegados,
    conducta := fun s => s.numeroRepresentantesFijado && s.fechaTopeFijada },
  { id := "2.n5", modalidad := .obligacion, destinatario := "La mesa electoral",
    texto := "Recibirá y proclamará las candidaturas que se presenten",
    supuesto := fun s => s.eleccionesDelegados, conducta := fun s => s.candidaturasProclamadas },
  { id := "2.n6", modalidad := .obligacion, destinatario := "La mesa electoral",
    texto := "Señalará la fecha de votación",
    supuesto := fun s => s.eleccionesDelegados, conducta := fun s => s.fechaVotacionSenalada },
  { id := "2.n7", modalidad := .obligacion, destinatario := "La mesa electoral",
    texto := "Redactará el acta de escrutinio en un plazo no superior a tres días naturales",
    supuesto := fun s => s.eleccionesDelegados,
    conducta := fun s => s.actaEscrutinio && s.diasActaEscrutinio ≤ 3 },
  { id := "2.n8", modalidad := .obligacion, destinatario := "la mesa",
    texto := "Los plazos para cada uno de los actos serán señalados por la mesa con criterios de razonabilidad y según lo aconsejen las circunstancias",
    supuesto := fun s => s.eleccionesDelegados,
    conducta := fun s => s.plazosSenalados && L.criteriosRazonabilidad && L.segunCircunstancias },
  { id := "2.n9", modalidad := .prohibicion,
    texto := "entre su constitución y la fecha de las elecciones no mediarán más de diez días",
    supuesto := fun s => s.eleccionesDelegados,
    conducta := fun s => s.diasConstitucionElecciones > 10 },
  { id := "2.n10", modalidad := .obligacion,
    texto := "desde la constitución de la mesa hasta los actos de votación y proclamación de candidatos electos habrán de transcurrir veinticuatro horas",
    supuesto := fun s => s.eleccionesDelegados && s.centroHastaTreinta && s.unSoloDelegado,
    conducta := fun s => s.horasHastaVotacion ≤ 24 },
  { id := "2.n11", modalidad := .obligacion, destinatario := "la mesa",
    texto := "debiendo en todo caso la mesa hacer pública con la suficiente antelación la hora de celebración de la votación",
    supuesto := fun s => s.eleccionesDelegados && s.centroHastaTreinta && s.unSoloDelegado,
    conducta := fun s => s.horaVotacionPublicada && L.antelacionSuficiente },
  { id := "2.n12", modalidad := .obligacion,
    texto := "se hará constar en el acta, así como la resolución que haya tomado la mesa",
    supuesto := fun s => s.eleccionesDelegados && s.reclamacionPresentada,
    conducta := fun s => s.reclamacionEnActa && s.resolucionReclamacion },
  -- a3
  { id := "3.n1", modalidad := .obligacion, destinatario := "la mesa electoral",
    texto := "solicitará al empresario el censo laboral",
    supuesto := fun s => s.eleccionesComite, conducta := fun s => s.censoSolicitado },
  { id := "3.n2", modalidad := .obligacion, destinatario := "la mesa electoral",
    texto := "confeccionará, con los medios que le habrá de facilitar este, la lista de electores",
    supuesto := fun s => s.eleccionesComite && s.censoSolicitado,
    conducta := fun s => s.listaConfeccionada },
  { id := "3.n3", modalidad := .obligacion, destinatario := "el empresario",
    texto := "con los medios que le habrá de facilitar este",
    supuesto := fun s => s.eleccionesComite, conducta := fun s => s.mediosFacilitados },
  { id := "3.n4", modalidad := .obligacion,
    texto := "Esta se hará pública en los tablones de anuncios mediante su exposición durante un tiempo no inferior a setenta y dos horas",
    supuesto := fun s => s.eleccionesComite,
    conducta := fun s => s.listaPublicada && s.horasExposicion ≥ 72 },
  { id := "3.n5", modalidad := .obligacion, destinatario := "La mesa",
    texto := "La mesa resolverá cualquier incidencia o reclamación relativa a inclusiones, exclusiones o correcciones",
    supuesto := fun s => s.eleccionesComite && s.incidenciaReclamacion,
    conducta := fun s => s.incidenciaResuelta },
  { id := "3.n6", modalidad := .obligacion, destinatario := "La mesa",
    texto := "Publicará la lista definitiva dentro de las veinticuatro horas siguientes",
    supuesto := fun s => s.eleccionesComite,
    conducta := fun s => s.listaDefinitivaPublicada && s.horasListaDefinitiva ≤ 24 },
  -- ref: ET art. 66
  { id := "3.n7", modalidad := .obligacion, destinatario := "la mesa, o el conjunto de ellas",
    texto := "la mesa, o el conjunto de ellas, determinará el número de miembros del comité que hayan de ser elegidos en aplicación de lo dispuesto en el artículo 66",
    supuesto := fun s => s.eleccionesComite, conducta := fun s => s.numeroMiembrosDeterminado },
  { id := "3.n8", modalidad := .obligacion,
    texto := "Las candidaturas se presentarán durante los nueve días siguientes a la publicación de la lista definitiva de electores",
    supuesto := fun s => s.eleccionesComite && s.listaDefinitivaPublicada,
    conducta := fun s => s.candidaturasPresentadas },
  { id := "3.n9", modalidad := .obligacion,
    texto := "La proclamación se hará en los dos días laborables después de concluido dicho plazo, publicándose en los tablones referidos",
    supuesto := fun s => s.eleccionesComite, conducta := fun s => s.proclamacionHecha },
  { id := "3.n10", modalidad := .permiso,
    texto := "se podrá reclamar dentro del día laborable siguiente",
    supuesto := fun s => s.eleccionesComite, conducta := fun s => s.reclamacionProclamacion },
  { id := "3.n11", modalidad := .obligacion, destinatario := "la mesa",
    texto := "resolviendo la mesa en el posterior día hábil",
    supuesto := fun s => s.eleccionesComite && s.reclamacionProclamacion,
    conducta := fun s => s.reclamacionResueltaProclamacion },
  { id := "3.n12", modalidad := .obligacion,
    texto := "Entre la proclamación de candidatos y la votación mediarán al menos cinco días",
    supuesto := fun s => s.eleccionesComite,
    conducta := fun s => s.diasProclamacionVotacion ≥ 5 }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoInfraccion (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

-- a1: propósito comunicado, traslado en plazo, promotores al día, acta otorgada.
example : veredictoConforme
    { propositoComunicado := true, trasladoDado := true, diasTraslado := 7,
      promotoresInformados := true, actaConstitucion := true, fechaIniciacionFijada := true }
    = .robusto := by decide +kernel

-- a1: sin traslado, infracción de 1.n1 en toda lectura.
example : veredictoInfraccion "1.n1" { propositoComunicado := true, trasladoDado := false }
    = .robusto := by decide +kernel

-- a1: traslado a los 8 días, fuera del plazo de siete.
example : veredictoInfraccion "1.n1"
    { propositoComunicado := true, trasladoDado := true, diasTraslado := 8,
      promotoresInformados := true, actaConstitucion := true }
    = .robusto := by decide +kernel

-- a1: la constitución formal mediante acta es un efecto que se produce.
example : veredictoEfecto "1.n3" { propositoComunicado := true, actaConstitucion := true }
    = .robusto := by decide +kernel

-- a2: todas las funciones cumplidas y plazos ≤ 10 días; sólo 2.n8 depende de la lectura.
example : veredictoConforme
    { eleccionesDelegados := true, censoRemitido := true, censoNormalizado := true,
      censoPublicado := true, numeroRepresentantesFijado := true, fechaTopeFijada := true,
      candidaturasProclamadas := true, fechaVotacionSenalada := true, actaEscrutinio := true,
      diasActaEscrutinio := 3, plazosSenalados := true, diasConstitucionElecciones := 10 }
    = .interpretativo := by decide +kernel

-- a2: 11 días entre constitución y elecciones, prohibido en toda lectura.
example : veredictoInfraccion "2.n9"
    { eleccionesDelegados := true, diasConstitucionElecciones := 11 }
    = .robusto := by decide +kernel

-- a2: centro de ≤ 30 con un delegado, 30 h hasta la votación (> 24 h).
example : veredictoInfraccion "2.n10"
    { eleccionesDelegados := true, centroHastaTreinta := true, unSoloDelegado := true,
      horasHastaVotacion := 30 }
    = .robusto := by decide +kernel

-- a2: hora publicada, pero «suficiente antelación» es término abierto.
example : veredictoInfraccion "2.n11"
    { eleccionesDelegados := true, centroHastaTreinta := true, unSoloDelegado := true,
      horasHastaVotacion := 24, horaVotacionPublicada := true }
    = .interpretativo := by decide +kernel

-- a3: todo el procedimiento cumplido; ninguna norma de a3 depende de la lectura.
example : veredictoConforme
    { eleccionesComite := true, censoSolicitado := true, mediosFacilitados := true,
      listaConfeccionada := true, listaPublicada := true, horasExposicion := 72,
      listaDefinitivaPublicada := true, horasListaDefinitiva := 24,
      numeroMiembrosDeterminado := true, candidaturasPresentadas := true,
      proclamacionHecha := true, diasProclamacionVotacion := 5 }
    = .robusto := by decide +kernel

-- a3: exposición de la lista de electores por 48 h (< 72 h).
example : veredictoInfraccion "3.n4"
    { eleccionesComite := true, listaPublicada := true, horasExposicion := 48 }
    = .robusto := by decide +kernel

-- a3: 4 días entre proclamación y votación (< 5 días).
example : veredictoInfraccion "3.n12"
    { eleccionesComite := true, diasProclamacionVotacion := 4 }
    = .robusto := by decide +kernel

end ET.A74
