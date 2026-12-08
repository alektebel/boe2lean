import LexBOE
/-!
# ET art. 6 — Trabajo de los menores

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* La autorización de espectáculos (a6.4) se trata como lex specialis implícita que
  levanta la prohibición general de admisión (a6.1).
* «Trabajos nocturnos» y «horas extraordinarias» se toman como hechos (definidos en
  otros preceptos, no formalizados aquí).
-/

namespace ET.A6
open LexBOE

/-- Hechos de una situación de trabajo de menores. -/
structure Caso where
  menor16 : Bool := false
  menor18 : Bool := false
  admisionAlTrabajo : Bool := false
  trabajoNocturno : Bool := false
  actividadLimitada : Bool := false
  horasExtraordinarias : Bool := false
  intervencionEspectaculo : Bool := false
  autorizacionLaboral : Bool := false
  permisoPorEscrito : Bool := false
  permisoActosDeterminados : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a6.2 «aquellas actividades o puestos de trabajo respecto a los que se establezcan
  limitaciones a su contratación conforme a lo dispuesto en la Ley 31/1995, de 8 de
  noviembre, de Prevención de Riesgos Laborales, y en las normas reglamentarias
  aplicables»: ¿la actividad o puesto está entre los limitados? -/
  actividadConLimitacionesPRL : Bool
  /-- a6.4 «en casos excepcionales»: ¿el caso es excepcional? -/
  casoExcepcional : Bool
  /-- a6.4 «no suponga peligro para su salud ni para su formación profesional y
  humana»: ¿la intervención supone peligro? -/
  suponePeligro : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a6.1
  { id := "1.n1", modalidad := .prohibicion,
    texto := "Se prohíbe la admisión al trabajo a los menores de dieciséis años",
    supuesto := fun s => s.menor16,
    conducta := fun s => s.admisionAlTrabajo },
  -- a6.2
  -- ref: Ley 31/1995, de 8 de noviembre, de Prevención de Riesgos Laborales, y normas
  -- reglamentarias aplicables: no se formalizan.
  { id := "2.n1", modalidad := .prohibicion,
    destinatario := "Los trabajadores menores de dieciocho años",
    texto := "no podrán realizar trabajos nocturnos",
    supuesto := fun s => s.menor18,
    conducta := fun s => s.trabajoNocturno },
  { id := "2.n2", modalidad := .prohibicion,
    destinatario := "Los trabajadores menores de dieciocho años",
    texto := "ni aquellas actividades o puestos de trabajo respecto a los que se establezcan limitaciones a su contratación conforme a lo dispuesto en la Ley 31/1995, de 8 de noviembre, de Prevención de Riesgos Laborales, y en las normas reglamentarias aplicables",
    supuesto := fun s => s.menor18 && L.actividadConLimitacionesPRL,
    conducta := fun s => s.actividadLimitada },
  -- a6.3
  { id := "3.n1", modalidad := .prohibicion,
    texto := "Se prohíbe realizar horas extraordinarias a los menores de dieciocho años",
    supuesto := fun s => s.menor18,
    conducta := fun s => s.horasExtraordinarias },
  -- a6.4
  { id := "4.n1", modalidad := .permiso, destinatario := "la autoridad laboral",
    texto := "solo se autorizará en casos excepcionales por la autoridad laboral, siempre que no suponga peligro para su salud ni para su formación profesional y humana",
    supuesto := fun s => s.menor16 && s.intervencionEspectaculo && s.autorizacionLaboral
        && L.casoExcepcional && !L.suponePeligro,
    conducta := fun s => s.intervencionEspectaculo,
    -- Lex specialis no marcada en el texto: la autorización levanta la prohibición del a6.1.
    excepcionDe := ["1.n1"], implicita := true },
  { id := "4.n2", modalidad := .obligacion,
    texto := "El permiso deberá constar por escrito y para actos determinados",
    supuesto := fun s => s.autorizacionLaboral,
    conducta := fun s => s.permisoPorEscrito && s.permisoActosDeterminados }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoInfringe (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

/-- a6.1: menor de 16 admitido al trabajo: infracción en toda lectura. -/
example : veredictoConforme { menor16 := true, admisionAlTrabajo := true } = .contradictorio := by decide +kernel

/-- a6.1: menor de 16 sin admisión: conforme. -/
example : veredictoConforme { menor16 := true, admisionAlTrabajo := false } = .robusto := by decide +kernel

/-- a6.1: mayor de 16 admitido: la prohibición no aplica. -/
example : veredictoConforme { menor16 := false, admisionAlTrabajo := true } = .robusto := by decide +kernel

/-- a6.1+a6.4: menor de 16 admitido a un espectáculo autorizado: conforme sólo si el
caso es «excepcional» y «no supone peligro». -/
example : veredictoConforme
    { menor16 := true, admisionAlTrabajo := true, intervencionEspectaculo := true,
      autorizacionLaboral := true, permisoPorEscrito := true, permisoActosDeterminados := true }
    = .interpretativo := by decide +kernel

/-- a6.2: menor de 18 en trabajo nocturno: infracción en toda lectura. -/
example : veredictoConforme { menor18 := true, trabajoNocturno := true } = .contradictorio := by decide +kernel

/-- a6.2: menor de 18 en actividad limitada: depende de si la actividad está entre las
cuyas contrataciones limita la LPRL. -/
example : veredictoConforme { menor18 := true, actividadLimitada := true } = .interpretativo := by decide +kernel

/-- a6.2: mayor de 18 en trabajo nocturno: la prohibición no aplica. -/
example : veredictoConforme { menor18 := false, trabajoNocturno := true } = .robusto := by decide +kernel

/-- a6.2: menor de 18 sin trabajo nocturno ni actividad limitada: conforme. -/
example : veredictoConforme { menor18 := true, trabajoNocturno := false, actividadLimitada := false } = .robusto := by decide +kernel

/-- a6.3: menor de 18 con horas extraordinarias: infracción en toda lectura. -/
example : veredictoConforme { menor18 := true, horasExtraordinarias := true } = .contradictorio := by decide +kernel

/-- a6.3: menor de 18 sin horas extraordinarias: conforme. -/
example : veredictoConforme { menor18 := true, horasExtraordinarias := false } = .robusto := by decide +kernel

/-- a6.3: mayor de 18 con horas extraordinarias: la prohibición no aplica. -/
example : veredictoConforme { menor18 := false, horasExtraordinarias := true } = .robusto := by decide +kernel

/-- a6.4: permiso otorgado sin constar por escrito: se infringe en toda lectura. -/
example : veredictoInfringe "4.n2" { autorizacionLaboral := true, permisoPorEscrito := false } = .robusto := by decide +kernel

/-- a6.4: menor de 16 admitido a un espectáculo sin autorización: la prohibición del a6.1
se mantiene en toda lectura. -/
example : veredictoConforme
    { menor16 := true, admisionAlTrabajo := true, intervencionEspectaculo := true,
      autorizacionLaboral := false } = .contradictorio := by decide +kernel

/-- a6.4: permiso escrito y para actos determinados: nunca se infringe la obligación. -/
example : veredictoInfringe "4.n2"
    { autorizacionLaboral := true, permisoPorEscrito := true, permisoActosDeterminados := true }
    = .contradictorio := by decide +kernel

end ET.A6
