import LexBOE
/-!
# ET art. 17 — No discriminación en las relaciones laborales

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las cláusulas «No obstante lo dispuesto en el apartado anterior» (a3) y «Sin perjuicio de
  lo dispuesto en los apartados anteriores» (a4) no se traducen como `excepcionDe`: son
  referencias a otros apartados con destinatarios distintos (la ley / el Gobierno / la
  negociación colectiva), no excepciones entre normas de este artículo que la semántica de
  LexBOE (bloquear la norma general) pueda modelar sin falsear su sentido.
-/

namespace ET.A17
open LexBOE

/-- Hechos de una situación de no discriminación. -/
structure Caso where
  -- a1
  preceptoReglamentario : Bool := false
  clausulaConvenio : Bool := false
  pactoIndividual : Bool := false
  decisionUnilateralEmpresario : Bool := false
  discriminacionEdadODiscapacidad : Bool := false
  discriminacionOtrasCausas : Bool := false
  ordenDiscriminar : Bool := false
  decisionDesfavorableReclamacion : Bool := false
  incumplimientoMedidasLGTBI : Bool := false
  -- a2
  exclusionesReservasPreferenciasPorLey : Bool := false
  -- a3
  medidasReservaDuracionPreferencia : Bool := false
  subvencionesDesgravaciones : Bool := false
  gruposDificultadesEspeciales : Bool := false
  regulacionMedidas : Bool := false
  consultaPrevia : Bool := false
  consultaAMasRepresentativas : Bool := false
  orientacionPrioritaria : Bool := false
  priorizaEmpleoEstable : Bool := false
  -- a4
  accionPositiva : Bool := false
  reservasPreferenciasContratacion : Bool := false
  preferenciaSexoMenosRepresentado : Bool := false
  igualdadIdoneidad : Bool := false
  medidasClasificacionPromocionFormacion : Bool := false
  preferenciaAccesoGrupo : Bool := false
  -- a5
  planIgualdad : Bool := false
  planAjustadoLegislacion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a3.n2 «grupos específicos de trabajadores que encuentren dificultades especiales para
  acceder al empleo»: ¿la medida exige «dificultades especiales» (true) o basta cualquier
  dificultad (false)? -/
  dificultadesEspeciales : Bool
  /-- a3.n3 «las organizaciones sindicales y asociaciones empresariales más representativas»:
  ¿la consulta debe dirigirse a las «más representativas» (true) o basta una consulta
  genérica (false)? -/
  masRepresentativas : Bool
  /-- a3.n4 «se orientarán prioritariamente»: ¿exige una orientación prioritaria efectiva
  (true) o basta una orientación (false)? -/
  prioridadExigible : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .nulidad,
    texto := "Se entenderán nulos y sin efecto los preceptos reglamentarios, las cláusulas de los convenios colectivos, los pactos individuales y las decisiones unilaterales del empresario",
    supuesto := fun s => (s.preceptoReglamentario || s.clausulaConvenio || s.pactoIndividual || s.decisionUnilateralEmpresario) &&
        (s.discriminacionEdadODiscapacidad || s.discriminacionOtrasCausas),
    conducta := fun s => s.preceptoReglamentario || s.clausulaConvenio || s.pactoIndividual || s.decisionUnilateralEmpresario },
  { id := "1.n2", modalidad := .nulidad, destinatario := "la empresa",
    texto := "Serán igualmente nulas las órdenes de discriminar y las decisiones adoptadas por la empresa",
    supuesto := fun s => s.ordenDiscriminar || s.decisionDesfavorableReclamacion,
    conducta := fun s => s.ordenDiscriminar || s.decisionDesfavorableReclamacion },
  -- ref: ET art. 62.3 y 62.2 de la Ley para la igualdad real y efectiva de las personas trans
  -- y para la garantía de los derechos de las personas LGTBI (no formalizados).
  { id := "1.n3", modalidad := .efecto, destinatario := "las personas empleadoras",
    texto := "dará lugar a la asunción de responsabilidad de las personas empleadoras",
    supuesto := fun s => s.incumplimientoMedidasLGTBI,
    conducta := fun _ => true },
  -- a2
  { id := "2.n1", modalidad := .permiso, destinatario := "la ley",
    texto := "Podrán establecerse por ley las exclusiones, reservas y preferencias para ser contratado libremente",
    supuesto := fun _ => true, conducta := fun s => s.exclusionesReservasPreferenciasPorLey },
  -- a3. «No obstante lo dispuesto en el apartado anterior» remite al a2; no es una excepción
  -- entre normas (la ley y el Gobierno son destinatarios distintos), sino una referencia.
  { id := "3.n1", modalidad := .permiso, destinatario := "el Gobierno",
    texto := "el Gobierno podrá regular medidas de reserva, duración o preferencia en el empleo que tengan por objeto facilitar la colocación de trabajadores demandantes de empleo",
    supuesto := fun _ => true, conducta := fun s => s.medidasReservaDuracionPreferencia },
  { id := "3.n2", modalidad := .permiso, destinatario := "el Gobierno",
    texto := "el Gobierno podrá otorgar subvenciones, desgravaciones y otras medidas para fomentar el empleo de grupos específicos de trabajadores que encuentren dificultades especiales para acceder al empleo",
    supuesto := fun s => s.subvencionesDesgravaciones && (!L.dificultadesEspeciales || s.gruposDificultadesEspeciales),
    conducta := fun s => s.subvencionesDesgravaciones },
  { id := "3.n3", modalidad := .obligacion, destinatario := "el Gobierno",
    texto := "La regulación de las mismas se hará previa consulta a las organizaciones sindicales y asociaciones empresariales más representativas",
    supuesto := fun s => s.regulacionMedidas,
    conducta := fun s => s.consultaPrevia && (!L.masRepresentativas || s.consultaAMasRepresentativas) },
  { id := "3.n4", modalidad := .obligacion, destinatario := "el Gobierno",
    texto := "se orientarán prioritariamente a fomentar el empleo estable de los trabajadores desempleados y la conversión de contratos temporales en contratos por tiempo indefinido",
    supuesto := fun s => s.medidasReservaDuracionPreferencia || s.subvencionesDesgravaciones,
    conducta := fun s => s.orientacionPrioritaria && (!L.prioridadExigible || s.priorizaEmpleoEstable) },
  -- a4. «Sin perjuicio de lo dispuesto en los apartados anteriores» remite a los a1-a3; no es
  -- una excepción entre normas de este artículo, sino una referencia.
  { id := "4.n1", modalidad := .permiso, destinatario := "la negociación colectiva",
    texto := "la negociación colectiva podrá establecer medidas de acción positiva para favorecer el acceso de las mujeres a todas las profesiones",
    supuesto := fun _ => true, conducta := fun s => s.accionPositiva },
  { id := "4.n2", modalidad := .permiso, destinatario := "la negociación colectiva",
    texto := "podrá establecer reservas y preferencias en las condiciones de contratación",
    supuesto := fun _ => true, conducta := fun s => s.reservasPreferenciasContratacion },
  { id := "4.n3", modalidad := .derecho, destinatario := "las personas del sexo menos representado en el grupo profesional",
    texto := "tengan preferencia para ser contratadas las personas del sexo menos representado en el grupo profesional de que se trate",
    supuesto := fun s => s.reservasPreferenciasContratacion && s.igualdadIdoneidad,
    conducta := fun s => s.preferenciaSexoMenosRepresentado },
  { id := "4.n4", modalidad := .permiso, destinatario := "la negociación colectiva",
    texto := "la negociación colectiva podrá establecer este tipo de medidas en las condiciones de clasificación profesional, promoción y formación",
    supuesto := fun _ => true, conducta := fun s => s.medidasClasificacionPromocionFormacion },
  { id := "4.n5", modalidad := .derecho, destinatario := "las personas del sexo menos representado",
    texto := "tengan preferencia las personas del sexo menos representado para favorecer su acceso al grupo profesional o puesto de trabajo de que se trate",
    supuesto := fun s => s.medidasClasificacionPromocionFormacion && s.igualdadIdoneidad,
    conducta := fun s => s.preferenciaAccesoGrupo },
  -- a5. ref: Ley Orgánica 3/2007, de 22 de marzo, para la igualdad efectiva de mujeres y
  -- hombres (no formalizada).
  { id := "5.n1", modalidad := .obligacion, destinatario := "las empresas",
    texto := "El establecimiento de planes de igualdad en las empresas se ajustará a lo dispuesto en esta ley",
    supuesto := fun s => s.planIgualdad, conducta := fun s => s.planAjustadoLegislacion }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- a1
/-- Pacto individual con discriminación por sexo: nulo en toda lectura. -/
example : veredictoEfecto "1.n1" { pactoIndividual := true, discriminacionOtrasCausas := true } = .robusto := by decide +kernel

/-- Pacto individual sin discriminación: no hay nulidad. -/
example : veredictoEfecto "1.n1" { pactoIndividual := true } = .contradictorio := by decide +kernel

/-- Decisión unilateral del empresario por razón de edad: nula. -/
example : veredictoEfecto "1.n1" { decisionUnilateralEmpresario := true, discriminacionEdadODiscapacidad := true } = .robusto := by decide +kernel

/-- Orden de discriminar: nula. -/
example : veredictoEfecto "1.n2" { ordenDiscriminar := true } = .robusto := by decide +kernel

/-- Decisión empresarial desfavorable por reclamación: nula. -/
example : veredictoEfecto "1.n2" { decisionDesfavorableReclamacion := true } = .robusto := by decide +kernel

/-- Incumplimiento de las medidas LGTBI: asunción de responsabilidad. -/
example : veredictoEfecto "1.n3" { incumplimientoMedidasLGTBI := true } = .robusto := by decide +kernel

/-- Sin incumplimiento LGTBI: no se produce el efecto. -/
example : veredictoEfecto "1.n3" {} = .contradictorio := by decide +kernel

-- a2
/-- Exclusión establecida por ley: el permiso nunca infringe. -/
example : veredictoConforme { exclusionesReservasPreferenciasPorLey := true } = .robusto := by decide +kernel

/-- Sin exclusión por ley: conforme. -/
example : veredictoConforme { exclusionesReservasPreferenciasPorLey := false } = .robusto := by decide +kernel

/-- Regulación gubernamental con consulta a las más representativas: conforme. -/
example : veredictoConforme { exclusionesReservasPreferenciasPorLey := true, regulacionMedidas := true, consultaPrevia := true, consultaAMasRepresentativas := true } = .robusto := by decide +kernel

-- a3
/-- Regulación con consulta previa pero no a las «más representativas»: depende de la lectura. -/
example : veredictoConforme { regulacionMedidas := true, consultaPrevia := true, consultaAMasRepresentativas := false } = .interpretativo := by decide +kernel

/-- Regulación sin consulta previa: infracción en toda lectura. -/
example : veredictoConforme { regulacionMedidas := true, consultaPrevia := false } = .contradictorio := by decide +kernel

/-- Medidas con orientación prioritaria efectiva: conforme. -/
example : veredictoConforme { medidasReservaDuracionPreferencia := true, orientacionPrioritaria := true, priorizaEmpleoEstable := true } = .robusto := by decide +kernel

/-- Medidas orientadas pero sin prioridad efectiva: depende de si «prioritariamente» exige más. -/
example : veredictoConforme { medidasReservaDuracionPreferencia := true, orientacionPrioritaria := true, priorizaEmpleoEstable := false } = .interpretativo := by decide +kernel

/-- Medidas sin orientación alguna: infracción en toda lectura. -/
example : veredictoConforme { medidasReservaDuracionPreferencia := true, orientacionPrioritaria := false } = .contradictorio := by decide +kernel

-- a4
/-- Reserva de contratación sin preferencia al sexo menos representado: vulnera el derecho. -/
example : veredictoConforme { reservasPreferenciasContratacion := true, igualdadIdoneidad := true, preferenciaSexoMenosRepresentado := false } = .contradictorio := by decide +kernel

/-- Reserva de contratación con preferencia: conforme. -/
example : veredictoConforme { reservasPreferenciasContratacion := true, igualdadIdoneidad := true, preferenciaSexoMenosRepresentado := true } = .robusto := by decide +kernel

/-- Sin igualdad de idoneidad: el derecho no se activa. -/
example : veredictoConforme { reservasPreferenciasContratacion := true, igualdadIdoneidad := false } = .robusto := by decide +kernel

/-- Medida de clasificación sin preferencia: vulnera el derecho. -/
example : veredictoConforme { medidasClasificacionPromocionFormacion := true, igualdadIdoneidad := true, preferenciaAccesoGrupo := false } = .contradictorio := by decide +kernel

/-- Medida de clasificación con preferencia: conforme. -/
example : veredictoConforme { medidasClasificacionPromocionFormacion := true, igualdadIdoneidad := true, preferenciaAccesoGrupo := true } = .robusto := by decide +kernel

-- a5
/-- Plan de igualdad no ajustado a la ley: infracción. -/
example : veredictoConforme { planIgualdad := true, planAjustadoLegislacion := false } = .contradictorio := by decide +kernel

/-- Plan de igualdad ajustado: conforme. -/
example : veredictoConforme { planIgualdad := true, planAjustadoLegislacion := true } = .robusto := by decide +kernel

/-- Sin plan de igualdad: la obligación no se activa. -/
example : veredictoConforme { planIgualdad := false } = .robusto := by decide +kernel

end ET.A17
