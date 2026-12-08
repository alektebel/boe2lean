import LexBOE
/-!
# ET art. 4 — Derechos laborales

Modelado:
* Artículo declarativo: cada letra de los apartados 1 y 2 es un `derecho` de la persona
  trabajadora. La conducta es que el derecho se respete/haga efectivo; se infringe cuando
  el supuesto se cumple y la conducta es falsa.
* Los términos abiertos («su específica normativa», «adecuada», «la consideración debida
  a su dignidad», «específicamente») se cuantifican sobre `Lectura`.
* El encabezamiento del apartado 1 («Los trabajadores tienen como derechos básicos, con el
  contenido y alcance que…») no es una regla autónoma: cualifica a la lista; se captura
  mediante el bit `contenidoPorNormativaEspecifica`, usado en cada derecho del a1.
-/

namespace ET.A4
open LexBOE

/-- Hechos de una situación de derechos laborales. -/
structure Caso where
  esTrabajador : Bool := true
  relacionLaboral : Bool := true
  -- a1: derechos básicos
  trabajoLibreEleccion : Bool := true
  libreSindicacion : Bool := true
  negociacionColectiva : Bool := true
  medidasConflictoColectivo : Bool := true
  huelga : Bool := true
  reunion : Bool := true
  informacionConsultaParticipacion : Bool := true
  -- a2: derechos en la relación de trabajo
  ocupacionEfectiva : Bool := true
  promocionFormacion : Bool := true
  noDiscriminacion : Bool := true
  integridadFisica : Bool := true
  politicaPrevencion : Bool := true
  intimidadRespetada : Bool := true
  proteccionAcoso : Bool := true
  percepcionPuntual : Bool := true
  ejercicioAcciones : Bool := true
  noRepresalia : Bool := true
  otrosDerechos : Bool := true
  -- hecho usado por el término abierto del a1
  normativaEspecificaDesarrolla : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «con el contenido y alcance que para cada uno de los mismos disponga su específica
  normativa»: ¿la normativa específica sólo fija contenido y alcance del derecho (true) o
  condiciona su eficacia (false)? -/
  contenidoPorNormativaEspecifica : Bool
  /-- a2.d «una adecuada política de prevención de riesgos laborales»: ¿la política de
  prevención es adecuada? -/
  politicaPrevencionAdecuada : Bool
  /-- a2.e «la consideración debida a su dignidad»: ¿se dispensa la consideración debida
  a la dignidad? -/
  consideracionDignaDebida : Bool
  /-- a2.i «cuantos otros se deriven específicamente del contrato de trabajo»: ¿el derecho
  se deriva específicamente del contrato de trabajo? -/
  derivacionEspecificaContrato : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1: los derechos básicos (el encabezamiento cualifica; ver comentario inicial)
  { id := "1.n1", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "Trabajo y libre elección de profesión u oficio",
    supuesto := fun s => s.esTrabajador,
    conducta := fun s => s.trabajoLibreEleccion && (L.contenidoPorNormativaEspecifica || s.normativaEspecificaDesarrolla) },
  { id := "1.n2", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "Libre sindicación",
    supuesto := fun s => s.esTrabajador,
    conducta := fun s => s.libreSindicacion && (L.contenidoPorNormativaEspecifica || s.normativaEspecificaDesarrolla) },
  { id := "1.n3", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "Negociación colectiva",
    supuesto := fun s => s.esTrabajador,
    conducta := fun s => s.negociacionColectiva && (L.contenidoPorNormativaEspecifica || s.normativaEspecificaDesarrolla) },
  { id := "1.n4", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "Adopción de medidas de conflicto colectivo",
    supuesto := fun s => s.esTrabajador,
    conducta := fun s => s.medidasConflictoColectivo && (L.contenidoPorNormativaEspecifica || s.normativaEspecificaDesarrolla) },
  { id := "1.n5", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "Huelga",
    supuesto := fun s => s.esTrabajador,
    conducta := fun s => s.huelga && (L.contenidoPorNormativaEspecifica || s.normativaEspecificaDesarrolla) },
  { id := "1.n6", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "Reunión",
    supuesto := fun s => s.esTrabajador,
    conducta := fun s => s.reunion && (L.contenidoPorNormativaEspecifica || s.normativaEspecificaDesarrolla) },
  { id := "1.n7", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "Información, consulta y participación en la empresa",
    supuesto := fun s => s.esTrabajador,
    conducta := fun s => s.informacionConsultaParticipacion && (L.contenidoPorNormativaEspecifica || s.normativaEspecificaDesarrolla) },
  -- a2: derechos en la relación de trabajo
  { id := "2.n1", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "A la ocupación efectiva",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.ocupacionEfectiva },
  { id := "2.n2", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "A la promoción y formación profesional en el trabajo, incluida la dirigida a su adaptación a las modificaciones operadas en el puesto de trabajo, así como al desarrollo de planes y acciones formativas tendentes a favorecer su mayor empleabilidad",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.promocionFormacion },
  -- ref: ET art. 4.2.c «dentro de los límites marcados por esta ley»
  { id := "2.n3", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "A no ser discriminadas directa o indirectamente para el empleo o, una vez empleados, por razones de estado civil, edad dentro de los límites marcados por esta ley, origen racial o étnico, condición social, religión o convicciones, ideas políticas, orientación sexual, identidad sexual, expresión de género, características sexuales, afiliación o no a un sindicato, por razón de lengua dentro del Estado español, discapacidad, así como por razón de sexo, incluido el trato desfavorable dispensado a mujeres u hombres por el ejercicio de los derechos de conciliación o corresponsabilidad de la vida familiar y laboral",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.noDiscriminacion },
  { id := "2.n4", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "A su integridad física y a una adecuada política de prevención de riesgos laborales",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.integridadFisica && s.politicaPrevencion && L.politicaPrevencionAdecuada },
  { id := "2.n5", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "Al respeto de su intimidad y a la consideración debida a su dignidad, comprendida la protección frente al acoso por razón de origen racial o étnico, religión o convicciones, discapacidad, edad u orientación sexual, y frente al acoso sexual y al acoso por razón de sexo",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.intimidadRespetada && s.proteccionAcoso && L.consideracionDignaDebida },
  { id := "2.n6", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "A la percepción puntual de la remuneración pactada o legalmente establecida",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.percepcionPuntual },
  { id := "2.n7", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "Al ejercicio individual de las acciones derivadas de su contrato de trabajo",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.ejercicioAcciones },
  { id := "2.n8", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "A no sufrir ningún trato desfavorable, perjuicio o represalia como consecuencia del ejercicio o reclamación de sus derechos laborales, incluida la formulación de reclamaciones ante la empresa o el ejercicio de acciones o la iniciación de procedimientos administrativos o judiciales dirigidos a exigir su cumplimiento, ya sea directamente o a través de la representación legal de las personas trabajadoras",
    supuesto := fun s => s.relacionLaboral,
    conducta := fun s => s.noRepresalia },
  { id := "2.n9", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "A cuantos otros se deriven específicamente del contrato de trabajo",
    supuesto := fun s => s.relacionLaboral && s.otrosDerechos,
    conducta := fun _ => L.derivacionEspecificaContrato }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- a1: huelga respetada y la normativa específica la desarrolla: conforme en toda lectura
(sólo se evalúan los derechos del a1, pues no hay relación de trabajo). -/
example : veredictoConforme { relacionLaboral := false, normativaEspecificaDesarrolla := true } = .robusto := by decide +kernel

/-- a1: se impide la huelga: el derecho se infringe en toda lectura. -/
example : veredictoConforme { relacionLaboral := false, huelga := false } = .contradictorio := by decide +kernel

/-- a1: la huelga se respetó, pero la normativa específica no la desarrolla: conforme sólo
si se lee que la remisión no condiciona la eficacia del derecho. -/
example : veredictoConforme { relacionLaboral := false, normativaEspecificaDesarrolla := false } = .interpretativo := by decide +kernel

/-- a2: no hay ocupación efectiva: el derecho se infringe en toda lectura. -/
example : veredictoConforme { ocupacionEfectiva := false } = .contradictorio := by decide +kernel

/-- a2: todos los hechos son favorables, pero «adecuada», «la consideración debida» y
«específicamente» quedan abiertos: el cumplimiento depende de la lectura. -/
example : veredictoConforme { relacionLaboral := true } = .interpretativo := by decide +kernel

/-- a2: sin relación de trabajo, ninguno de los derechos del apartado 2 es exigible:
conforme en toda lectura. -/
example : veredictoConforme { relacionLaboral := false } = .robusto := by decide +kernel

end ET.A4

