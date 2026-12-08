import LexBOE
/-!
# ET art. 23 — Promoción y formación profesional en el trabajo

Modelado:
* La antigüedad se mide en años (`antiguedadAnios`); el umbral «al menos un año» es `≥ 1`.
  Las horas del permiso se cuentan en `horasPermisoAnuales`. No aparecen meses, así que no
  se define `mes`.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* La acumulación quinquenal del permiso (a3) y los créditos formativos (a1.d) se modelan de
  forma simplificada (ver `-- NO FORMALIZADO` más abajo).
-/

namespace ET.A23
open LexBOE

/-- Hechos de una situación de promoción y formación profesional. -/
structure Caso where
  -- a1.a
  cursaEstudios : Bool := false
  regimenTrabajoADistancia : Bool := false
  puestoCompatible : Bool := false
  permisosExamenDisfrutados : Bool := false
  preferenciaConcedida : Bool := false
  -- a1.b
  asisteCursosFP : Bool := false
  adaptacionJornada : Bool := false
  -- a1.c
  solicitaPermisoFormacion : Bool := false
  permisoFormacionConcedido : Bool := false
  -- a1.d
  modificacionesPuesto : Bool := false
  formacionAdaptacion : Bool := false
  costeACargoEmpresa : Bool := false
  creditosFormacion : Bool := false
  tiempoTrabajoEfectivo : Bool := false
  -- a2
  negociacionColectiva : Bool := false
  terminosPactados : Bool := false
  -- a3
  antiguedadAnios : Nat := 0
  horasPermisoAnuales : Nat := 0
  puedeRealizarAcciones : Bool := false
  -- plan de formación (iniciativa empresarial o compromiso de negociación colectiva)
  planFormacion : Bool := false
  formacionObligatoriaEmpresa : Bool := false
  incluidaEnDerecho : Bool := false
  convenioRegulaDisfrute : Bool := false
  mutuoAcuerdo : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.a «cuando curse con regularidad estudios…»: ¿los estudios se cursan «con regularidad»? -/
  conRegularidad : Bool
  /-- a1.d «A la formación necesaria…»: ¿qué formación es la «necesaria» para la adaptación? -/
  formacionNecesaria : Bool
  /-- a2 «criterios y sistemas que garanticen la ausencia de discriminación, tanto directa
  como indirecta»: ¿garantizan la ausencia de discriminación? -/
  garantizanNoDiscriminacion : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1.a
  { id := "1.n1", modalidad := .derecho, destinatario := "El trabajador",
    texto := "Al disfrute de los permisos necesarios para concurrir a exámenes",
    supuesto := fun s => s.cursaEstudios && L.conRegularidad,
    conducta := fun s => s.permisosExamenDisfrutados },
  { id := "1.n2", modalidad := .derecho, destinatario := "El trabajador",
    texto := "una preferencia a elegir turno de trabajo y a acceder al trabajo a distancia",
    supuesto := fun s => s.cursaEstudios && L.conRegularidad &&
      s.regimenTrabajoADistancia && s.puestoCompatible,
    conducta := fun s => s.preferenciaConcedida },
  -- a1.b
  { id := "1.n3", modalidad := .derecho, destinatario := "El trabajador",
    texto := "A la adaptación de la jornada ordinaria de trabajo para la asistencia a cursos de formación profesional",
    supuesto := fun s => s.asisteCursosFP,
    conducta := fun s => s.adaptacionJornada },
  -- a1.c
  { id := "1.n4", modalidad := .derecho, destinatario := "El trabajador",
    texto := "A la concesión de los permisos oportunos de formación o perfeccionamiento profesional con reserva del puesto de trabajo",
    supuesto := fun s => s.solicitaPermisoFormacion,
    conducta := fun s => s.permisoFormacionConcedido },
  -- a1.d
  { id := "1.n5", modalidad := .derecho, destinatario := "El trabajador",
    texto := "A la formación necesaria para su adaptación a las modificaciones operadas en el puesto de trabajo",
    supuesto := fun s => s.modificacionesPuesto && L.formacionNecesaria,
    conducta := fun s => s.formacionAdaptacion },
  { id := "1.n6", modalidad := .obligacion, destinatario := "la empresa",
    texto := "La misma correrá a cargo de la empresa",
    supuesto := fun s => s.modificacionesPuesto && L.formacionNecesaria,
    conducta := fun s => s.costeACargoEmpresa },
  -- «sin perjuicio» aquí no excepciona a 1.n6: es un permiso autónomo sobre los créditos.
  { id := "1.n7", modalidad := .permiso,
    texto := "sin perjuicio de la posibilidad de obtener a tal efecto los créditos destinados a la formación",
    supuesto := fun s => s.modificacionesPuesto,
    conducta := fun s => s.creditosFormacion },
  { id := "1.n8", modalidad := .definicion,
    texto := "El tiempo destinado a la formación se considerará en todo caso tiempo de trabajo efectivo",
    supuesto := fun s => s.modificacionesPuesto && L.formacionNecesaria,
    conducta := fun s => s.tiempoTrabajoEfectivo },
  -- a2
  { id := "2.n1", modalidad := .obligacion, destinatario := "los negociadores",
    texto := "se pactarán los términos del ejercicio de estos derechos",
    supuesto := fun s => s.negociacionColectiva,
    conducta := fun s => s.terminosPactados },
  { id := "2.n2", modalidad := .obligacion, destinatario := "los negociadores",
    texto := "que se acomodarán a criterios y sistemas que garanticen la ausencia de discriminación, tanto directa como indirecta, entre trabajadores de uno y otro sexo",
    supuesto := fun s => s.negociacionColectiva && s.terminosPactados,
    conducta := fun _ => L.garantizanNoDiscriminacion },
  -- a3
  -- NO FORMALIZADO: «acumulables por un periodo de hasta cinco años» (acumulación
  -- plurianual del permiso); se comprueba sólo el umbral anual de 20 horas.
  -- ref: ET art. 23.3
  { id := "3.n1", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "tienen derecho a un permiso retribuido de veinte horas anuales de formación profesional para el empleo",
    supuesto := fun s => s.antiguedadAnios ≥ 1,
    conducta := fun s => s.horasPermisoAnuales ≥ 20 ||
      (s.puedeRealizarAcciones && s.planFormacion) },
  { id := "3.n2", modalidad := .definicion, destinatario := "el trabajador",
    texto := "El derecho se entenderá cumplido en todo caso cuando el trabajador pueda realizar las acciones formativas",
    supuesto := fun s => s.puedeRealizarAcciones && s.planFormacion,
    conducta := fun _ => true },
  -- «Sin perjuicio de lo anterior» no desactiva el derecho 3.n1: sólo prohíbe incluir en él
  -- la formación obligatoriamente empresarial, por lo que no se marca `excepcionDe`.
  -- ref: otras leyes
  { id := "3.n3", modalidad := .prohibicion,
    texto := "no podrá comprenderse en el derecho a que se refiere este apartado la formación que deba obligatoriamente impartir la empresa",
    supuesto := fun s => s.formacionObligatoriaEmpresa,
    conducta := fun s => s.incluidaEnDerecho },
  -- ref: convenio colectivo
  { id := "3.n4", modalidad := .obligacion, destinatario := "trabajador y empresario",
    texto := "En defecto de lo previsto en convenio colectivo, la concreción del modo de disfrute del permiso se fijará de mutuo acuerdo entre trabajador y empresario",
    supuesto := fun s => !s.convenioRegulaDisfrute,
    conducta := fun s => s.mutuoAcuerdo }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- a1.b: asistencia a cursos sin adaptación de jornada: infracción en toda lectura. -/
example : veredictoConforme { asisteCursosFP := true, convenioRegulaDisfrute := true }
    = .contradictorio := by decide +kernel

/-- a1.a: estudios sin permisos de examen; depende de si se cursan «con regularidad». -/
example : veredictoConforme { cursaEstudios := true, convenioRegulaDisfrute := true }
    = .interpretativo := by decide +kernel

/-- a1.d: modificaciones en el puesto sin formación ni coste; depende de si la formación es
«necesaria». -/
example : veredictoConforme { modificacionesPuesto := true, convenioRegulaDisfrute := true }
    = .interpretativo := by decide +kernel

/-- a1.b con jornada adaptada: conforme en toda lectura. -/
example : veredictoConforme
    { asisteCursosFP := true, adaptacionJornada := true, convenioRegulaDisfrute := true }
    = .robusto := by decide +kernel

/-- a2: negociación colectiva sin pactar términos: infracción en toda lectura. -/
example : veredictoConforme { negociacionColectiva := true, convenioRegulaDisfrute := true }
    = .contradictorio := by decide +kernel

/-- a2: términos pactados; si «garantizan la ausencia de discriminación» es abierto. -/
example : veredictoConforme
    { negociacionColectiva := true, terminosPactados := true, convenioRegulaDisfrute := true }
    = .interpretativo := by decide +kernel

/-- a2: sin negociación colectiva, conforme en toda lectura. -/
example : veredictoConforme { negociacionColectiva := false, convenioRegulaDisfrute := true }
    = .robusto := by decide +kernel

/-- a3: un año de antigüedad sin horas de formación: el derecho se infringe. -/
example : veredictoConforme { antiguedadAnios := 1, convenioRegulaDisfrute := true }
    = .contradictorio := by decide +kernel

/-- a3: formación obligatoriamente empresarial incluida en el derecho: prohibición infringida. -/
example : veredictoConforme
    { formacionObligatoriaEmpresa := true, incluidaEnDerecho := true, convenioRegulaDisfrute := true }
    = .contradictorio := by decide +kernel

/-- a3: veinte horas anuales concedidas: conforme en toda lectura. -/
example : veredictoConforme
    { antiguedadAnios := 1, horasPermisoAnuales := 20, convenioRegulaDisfrute := true }
    = .robusto := by decide +kernel

/-- a3: sin horas, pero con plan de formación accesible: el derecho se entiende cumplido. -/
example : veredictoConforme
    { antiguedadAnios := 1, puedeRealizarAcciones := true, planFormacion := true,
      convenioRegulaDisfrute := true }
    = .robusto := by decide +kernel

end ET.A23
