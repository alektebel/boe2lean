import LexBOE
/-!
# ET art. 19 — Seguridad y salud en el trabajo

Modelado:
* Duraciones en días (4 días de plazo, 24 horas); no aparecen meses.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* La remisión del art. 19.4 a la Ley 31/1995 no se formaliza (norma externa).
-/

namespace ET.A19
open LexBOE

/-- Hechos de una situación de seguridad y salud en el trabajo. -/
structure Caso where
  -- a19.1
  enPrestacion : Bool := true
  hayProteccion : Bool := false
  -- a19.2
  observaMedidas : Bool := true
  -- a19.3
  inspeccionControl : Bool := false
  organosEspecializados : Bool := false
  participaRepresentantes : Bool := false
  -- a19.4
  contratacion : Bool := false
  cambiosFunciones : Bool := false
  nuevasTecnologias : Bool := false
  formacionRecibida : Bool := false
  sigueFormacion : Bool := true
  realizaPracticas : Bool := true
  -- a19.5
  estadoRiesgo : Bool := false
  requerimientoEscrito : Bool := false
  peticionRealizada : Bool := false
  peticionAtendida : Bool := false
  diasParaAtender : Nat := 0
  seDirigenAutoridad : Bool := false
  alegacionesPresentadas : Bool := false
  requiereMedidas : Bool := false
  paralizaTrabajo : Bool := false
  informesTecnicos : Bool := false
  acuerdoParalizada : Bool := false
  mayoriaRepresentantes : Bool := false
  organoReunionPosible : Bool := true
  acuerdoComunicado : Bool := false
  resolucionEn24Horas : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición relevante. -/
structure Lectura where
  /-- a19.1 «una protección eficaz»: ¿la protección es eficaz? -/
  proteccionEficaz : Bool
  /-- a19.4 «suficiente y adecuada»: ¿la formación lo es? -/
  formacionSuficiente : Bool
  /-- a19.5 «una probabilidad seria y grave de accidente»: ¿se aprecia? -/
  probabilidadSeriaGrave : Bool
  /-- a19.5 «si apreciase las circunstancias alegadas»: ¿la autoridad las aprecia? -/
  circunstanciasAlegadas : Bool
  /-- a19.5 «un riesgo grave de accidente»: ¿se estima riesgo grave? -/
  riesgoGrave : Bool
  /-- a19.5 «el riesgo de accidente fuera inminente»: ¿es inminente? -/
  riesgoInminente : Bool
  /-- a19.5 «cuando no resulte posible reunir con la urgencia requerida»: ¿hay urgencia? -/
  urgenciaRequerida : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].flatMap fun f =>
        [true, false].map fun g => ⟨a, b, c, d, e, f, g⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .derecho, destinatario := "El trabajador",
    texto := "tendrá derecho a una protección eficaz en materia de seguridad y salud en el trabajo",
    supuesto := fun s => s.enPrestacion,
    conducta := fun s => s.hayProteccion && L.proteccionEficaz },
  { id := "2.n1", modalidad := .obligacion, destinatario := "El trabajador",
    texto := "está obligado a observar en su trabajo las medidas legales y reglamentarias de seguridad y salud en el trabajo",
    supuesto := fun _ => true,
    conducta := fun s => s.observaMedidas },
  { id := "3.n1", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tiene derecho a participar por medio de sus representantes legales en el centro de trabajo",
    supuesto := fun s => s.inspeccionControl && !s.organosEspecializados,
    conducta := fun s => s.participaRepresentantes },
  { id := "4.n1", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario está obligado a garantizar que cada trabajador reciba una formación teórica y práctica, suficiente y adecuada, en materia preventiva",
    supuesto := fun s => s.contratacion || s.cambiosFunciones || s.nuevasTecnologias,
    conducta := fun s => s.formacionRecibida && L.formacionSuficiente },
  { id := "4.n2", modalidad := .obligacion, destinatario := "El trabajador",
    texto := "El trabajador está obligado a seguir la formación y a realizar las prácticas",
    supuesto := fun s => s.formacionRecibida,
    conducta := fun s => s.sigueFormacion && s.realizaPracticas },
  -- NO FORMALIZADO: «Todo ello en los términos señalados en la Ley 31/1995 …» es remisión a norma externa.
  -- ref: Ley 31/1995, de 8 de noviembre, de Prevención de Riesgos Laborales
  { id := "5.n1", modalidad := .obligacion,
    destinatario := "Los delegados de prevención y, en su defecto, los representantes legales de los trabajadores en el centro de trabajo",
    texto := "requerirán al empresario por escrito para que adopte las medidas oportunas que hagan desaparecer el estado de riesgo",
    supuesto := fun s => s.estadoRiesgo && L.probabilidadSeriaGrave,
    conducta := fun s => s.requerimientoEscrito },
  { id := "5.n2", modalidad := .obligacion,
    destinatario := "los delegados de prevención y, en su defecto, los representantes legales de los trabajadores en el centro de trabajo",
    texto := "si la petición no fuese atendida en un plazo de cuatro días, se dirigirán a la autoridad competente",
    supuesto := fun s => s.peticionRealizada && (!s.peticionAtendida || s.diasParaAtender > 4),
    conducta := fun s => s.seDirigenAutoridad },
  { id := "5.n3", modalidad := .obligacion, destinatario := "la autoridad competente",
    texto := "esta, si apreciase las circunstancias alegadas, mediante resolución fundada, requerirá al empresario para que adopte las medidas de seguridad apropiadas o que suspenda sus actividades en la zona o local de trabajo o con el material en peligro",
    supuesto := fun s => s.alegacionesPresentadas && L.circunstanciasAlegadas,
    conducta := fun s => s.requiereMedidas },
  { id := "5.n4", modalidad := .permiso, destinatario := "la autoridad competente",
    texto := "También podrá ordenar, con los informes técnicos precisos, la paralización inmediata del trabajo si se estima un riesgo grave de accidente",
    supuesto := fun s => s.alegacionesPresentadas && L.riesgoGrave && s.informesTecnicos,
    conducta := fun s => s.paralizaTrabajo },
  { id := "5.n5", modalidad := .permiso, destinatario := "los representantes de los trabajadores",
    texto := "la paralización de las actividades podrá ser acordada por los representantes de los trabajadores, por mayoría de sus miembros",
    supuesto := fun s => L.riesgoInminente,
    conducta := fun s => s.acuerdoParalizada && s.mayoriaRepresentantes },
  { id := "5.n6", modalidad := .permiso, destinatario := "los delegados de prevención",
    texto := "Tal acuerdo podrá ser adoptado por decisión mayoritaria de los delegados de prevención cuando no resulte posible reunir con la urgencia requerida al órgano de representación del personal",
    supuesto := fun s => !s.organoReunionPosible && L.urgenciaRequerida,
    conducta := fun s => s.acuerdoParalizada },
  { id := "5.n7", modalidad := .obligacion, destinatario := "los representantes de los trabajadores",
    texto := "El acuerdo será comunicado de inmediato a la empresa y a la autoridad laboral",
    supuesto := fun s => s.acuerdoParalizada,
    conducta := fun s => s.acuerdoComunicado },
  { id := "5.n8", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "la cual, en veinticuatro horas, anulará o ratificará la paralización acordada",
    supuesto := fun s => s.acuerdoParalizada && s.acuerdoComunicado,
    conducta := fun s => s.resolucionEn24Horas }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- a19.1: prestación de servicios sin protección → derecho infringido en toda lectura. -/
example : veredictoConforme { enPrestacion := true, hayProteccion := false } = .contradictorio := by decide +kernel

/-- a19.1: con protección, ¿es «eficaz»? Depende de la lectura. -/
example : veredictoConforme { enPrestacion := true, hayProteccion := true } = .interpretativo := by decide +kernel

/-- a19.1: fuera de prestación de servicios, no aplica el derecho. -/
example : veredictoConforme { enPrestacion := false } = .robusto := by decide +kernel

/-- a19.2: no observar las medidas → obligación infringida. -/
example : veredictoConforme { observaMedidas := false, enPrestacion := false } = .contradictorio := by decide +kernel

/-- a19.2: observar las medidas → conforme. -/
example : veredictoConforme { observaMedidas := true, enPrestacion := false } = .robusto := by decide +kernel

/-- a19.2: incumplir la obligación de observar, aun con protección eficaz leída. -/
example : veredictoConforme { observaMedidas := false, enPrestacion := true, hayProteccion := true } = .contradictorio := by decide +kernel

/-- a19.3: inspección sin órganos especializados y sin participación → derecho infringido. -/
example : veredictoConforme
    { inspeccionControl := true, organosEspecializados := false,
      participaRepresentantes := false, enPrestacion := false } = .contradictorio := by decide +kernel

/-- a19.3: con participación → conforme. -/
example : veredictoConforme
    { inspeccionControl := true, organosEspecializados := false,
      participaRepresentantes := true, enPrestacion := false } = .robusto := by decide +kernel

/-- a19.3: hay órganos especializados → no aplica el derecho. -/
example : veredictoConforme
    { inspeccionControl := true, organosEspecializados := true,
      participaRepresentantes := false, enPrestacion := false } = .robusto := by decide +kernel

/-- a19.4: contratación sin formación → obligación del empresario infringida. -/
example : veredictoConforme
    { contratacion := true, formacionRecibida := false, enPrestacion := false } = .contradictorio := by decide +kernel

/-- a19.4: formación recibida, pero ¿«suficiente y adecuada»? Depende de la lectura. -/
example : veredictoConforme
    { contratacion := true, formacionRecibida := true, sigueFormacion := true,
      realizaPracticas := true, enPrestacion := false } = .interpretativo := by decide +kernel

/-- a19.4: el trabajador no sigue la formación → obligación infringida. -/
example : veredictoConforme
    { formacionRecibida := true, sigueFormacion := false, enPrestacion := false } = .contradictorio := by decide +kernel

/-- a19.5: petición no atendida y no se acude a la autoridad → obligación infringida. -/
example : veredictoConforme
    { peticionRealizada := true, peticionAtendida := false,
      seDirigenAutoridad := false, enPrestacion := false } = .contradictorio := by decide +kernel

/-- a19.5: la autoridad «aprecia las circunstancias alegadas» → depende de la lectura. -/
example : veredictoConforme
    { alegacionesPresentadas := true, requiereMedidas := false, enPrestacion := false }
    = .interpretativo := by decide +kernel

/-- a19.5: todas las obligaciones cumplidas → conforme en toda lectura. -/
example : veredictoConforme
    { enPrestacion := false, estadoRiesgo := true, requerimientoEscrito := true,
      peticionRealizada := true, peticionAtendida := true, seDirigenAutoridad := true,
      alegacionesPresentadas := true, requiereMedidas := true, acuerdoParalizada := true,
      acuerdoComunicado := true, resolucionEn24Horas := true } = .robusto := by decide +kernel

end ET.A19

