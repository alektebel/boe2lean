import LexBOE
/-!
# ET disposición adicional vigesimoquinta — Acciones formativas en los ERTE

Modelado:
* La disposición no tiene apartados numerados; se usa «0» como apartado (ids "0.n1"…).
* Los términos abiertos («las necesidades formativas reales», «de acuerdo con los requisitos
  y procedimientos establecidos en dichas normas») son `Bool` de `Lectura`; los veredictos
  cuantifican sobre ellos.
* refs: ET arts. 47 y 47 bis; LO 5/2002, de las Cualificaciones y de la Formación
  Profesional; Ley 30/2015, del sistema de formación profesional.
-/

namespace ET.Da_4
open LexBOE

/-- Hechos de una situación de acciones formativas en un ERTE. -/
structure Caso where
  hayErte : Bool := false                 -- reducción de jornada o suspensión (arts. 47 y 47 bis)
  accionesFormativas : Bool := false      -- la empresa desarrolla acciones formativas
  mejoraCompetencias : Bool := false      -- objetivo: mejora de competencias y empleabilidad
  accionesPriorizan : Bool := false       -- se priorizan acciones para necesidades formativas
  tipoLegal : Bool := false               -- a través de tipos de la LO 5/2002 o la Ley 30/2015
  otroSistemaAcreditado : Bool := false   -- a través de cualquier otro sistema de formación acreditada
  desarrolladasEnVentana : Bool := false  -- durante la reducción/suspensión en el ERTE, o en tiempo de trabajo
  respetaDescansos : Bool := true         -- descansos legalmente establecidos y conciliación
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «las necesidades formativas reales de las empresas y los trabajadores»: ¿qué acciones
  atienden necesidades formativas «reales»? -/
  necesidadesReales : Bool
  /-- «de acuerdo con los requisitos y procedimientos establecidos en dichas normas»: ¿las
  acciones se ajustan a los requisitos y procedimientos de la LO 5/2002 y la Ley 30/2015? -/
  cumpleRequisitos : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- ref: ET arts. 47 y 47 bis
  { id := "0.n1", modalidad := .permiso, destinatario := "las empresas",
    texto := "las empresas podrán desarrollar acciones formativas para cada una de las personas afectadas",
    supuesto := fun s => s.hayErte, conducta := fun s => s.accionesFormativas },
  { id := "0.n2", modalidad := .definicion,
    texto := "que tendrán como objetivo la mejora de las competencias profesionales y la empleabilidad de las personas trabajadoras",
    supuesto := fun s => s.hayErte && s.accionesFormativas, conducta := fun s => s.mejoraCompetencias },
  -- «aunque no tengan relación directa con la actividad desarrollada en la empresa» matiza
  -- el supuesto de recualificación; no añade una regla propia.
  { id := "0.n3", modalidad := .obligacion,
    texto := "se priorizará el desarrollo de acciones formativas dirigidas a atender las necesidades formativas reales de las empresas y los trabajadores",
    supuesto := fun s => s.accionesFormativas,
    conducta := fun s => s.accionesPriorizan && L.necesidadesReales },
  -- ref: LO 5/2002; Ley 30/2015
  { id := "0.n4", modalidad := .obligacion,
    texto := "Las acciones formativas se desarrollarán a través de cualquiera de los tipos de formación previstos en la Ley Orgánica 5/2002, de 19 de junio, de las Cualificaciones y de la Formación Profesional y en la Ley 30/2015, de 9 de septiembre, por la que se regula el sistema de formación profesional, de acuerdo con los requisitos y procedimientos establecidos en dichas normas, o a través de cualquier otro sistema de formación acreditada",
    supuesto := fun s => s.accionesFormativas,
    conducta := fun s => (s.tipoLegal && L.cumpleRequisitos) || s.otroSistemaAcreditado },
  { id := "0.n5", modalidad := .obligacion,
    texto := "Las acciones formativas deberán desarrollarse durante la aplicación de la reducción de la jornada o suspensión del contrato, en el ámbito de un expediente de regulación temporal de empleo, o en tiempo de trabajo",
    supuesto := fun s => s.accionesFormativas, conducta := fun s => s.desarrolladasEnVentana },
  -- ref: descansos legalmente establecidos (ET arts. 34 a 38)
  { id := "0.n6", modalidad := .obligacion,
    texto := "deberán respetarse los descansos legalmente establecidos y el derecho a la conciliación de la vida laboral, personal y familiar",
    supuesto := fun s => s.accionesFormativas, conducta := fun s => s.respetaDescansos }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- Sin acciones formativas: la disposición no llega a ninguna obligación. -/
example : veredictoConforme {} = .robusto := by decide +kernel

/-- Acciones formativas sin más: en toda lectura se incumplen la priorización (0.n3),
la vía de formación (0.n4) y la ventana temporal (0.n5). -/
example : veredictoConforme { accionesFormativas := true } = .contradictorio := by decide +kernel

/-- Todo conforme salvo que las acciones atiendan «necesidades formativas reales»:
el veredicto depende de cómo se lea ese término abierto. -/
example : veredictoConforme
    { accionesFormativas := true, accionesPriorizan := true, otroSistemaAcreditado := true,
      desarrolladasEnVentana := true }
    = .interpretativo := by decide +kernel

/-- Formación por los tipos legales y sin otro sistema acreditado: dependen a la vez de
«necesidades formativas reales» y de «los requisitos y procedimientos establecidos». -/
example : veredictoConforme
    { accionesFormativas := true, accionesPriorizan := true, tipoLegal := true,
      desarrolladasEnVentana := true }
    = .interpretativo := by decide +kernel

/-- Acciones que no respetan descansos ni conciliación: infracción de 0.n6 en toda lectura
(sumada a las de las reglas anteriores). -/
example : veredictoConforme { accionesFormativas := true, respetaDescansos := false }
    = .contradictorio := by decide +kernel

end ET.Da_4
