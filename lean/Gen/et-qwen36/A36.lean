import LexBOE
/-!
# ET art. 36 — Trabajo nocturno, trabajo a turnos y ritmo de trabajo

Modelado:
* Duraciones en horas/días/semanas según el texto.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Se omiten definiciones y remisiones que no generan conducta regulada decidible.
-/

namespace ET.A36
open LexBOE

structure Caso where
  -- a1
  esTrabajadorNocturno : Bool := false
  horasDiariasPromedio : Nat := 0
  haceHorasExtra : Bool := false
  recurreTrabajoNocturno : Bool := false
  informoAutoridadLaboral : Bool := false
  -- a2
  trabajoNocturno : Bool := false
  retribucionEspecifica : Bool := false
  salarioAtiendeNocturnidad : Bool := false
  compensacionPorDescansos : Bool := false
  -- a3
  procesosContinuos24h : Bool := false
  rotacionTurnos : Bool := false
  semanasConsecutivasNoche : Nat := 0
  adscripcionVoluntaria : Bool := false
  -- a4
  trabajadoresNocturnosOTurnos : Bool := false
  nivelProteccion : Bool := false
  nivelEquivalente : Bool := false
  trabajadoresNocturnos : Bool := false
  evaluacionSalud : Bool := false
  problemasSalud : Bool := false
  puestoDiurnoExiste : Bool := false
  puestoDiurnoAsignado : Bool := false
  -- a5
  organizaTrabajoSegunRitmo : Bool := false
  descansosConsideranExigencias : Bool := false
  deriving Repr

structure Lectura where
  /-- a1.2 «recurra regularmente»: ¿el recurso al trabajo nocturno es regular? -/
  recurraRegularmente : Bool
  /-- a2.2 «por su propia naturaleza»: ¿el trabajo es nocturno por su propia naturaleza? -/
  naturalezaPropia : Bool
  /-- a4.1 «adaptado a la naturaleza de su trabajo»: ¿qué nivel se considera adaptado? -/
  adaptadoANaturaleza : Bool
  /-- a4.2 «a intervalos regulares»: ¿qué intervalo se considera regular? -/
  intervalosRegulares : Bool
  /-- a4.3 «problemas de salud ligados al hecho de su trabajo nocturno»: ¿cuáles están ligados? -/
  ligadosAlTrabajoNocturno : Bool
  /-- a4.3 «profesionalmente aptos»: ¿qué se entiende por profesionalmente apto? -/
  aptoProfesionalmente : Bool
  /-- a5.2 «tenidas particularmente en cuenta»: ¿qué se entiende por particularmente? -/
  particularmente : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].flatMap fun f =>
        [true, false].map fun g => ⟨a, b, c, d, e, f, g⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  -- NO FORMALIZADO: 1.n1 (definición de trabajo nocturno) no genera conducta regulada.
  { id := "1.n2", modalidad := .obligacion, destinatario := "El empresario",
    texto := "deberá informar de ello a la autoridad laboral",
    supuesto := fun s => s.recurreTrabajoNocturno && L.recurraRegularmente,
    conducta := fun s => s.informoAutoridadLaboral },
  { id := "1.n3", modalidad := .prohibicion,
    texto := "no podrá exceder de ocho horas diarias de promedio, en un periodo de referencia de quince días",
    supuesto := fun s => s.esTrabajadorNocturno,
    conducta := fun s => s.horasDiariasPromedio > 8 },
  { id := "1.n4", modalidad := .prohibicion, destinatario := "Dichos trabajadores",
    texto := "no podrán realizar horas extraordinarias",
    supuesto := fun s => s.esTrabajadorNocturno,
    conducta := fun s => s.haceHorasExtra },
  -- NO FORMALIZADO: 1.n5 (definición de trabajador nocturno) depende de «normalmente» y «se prevea».
  -- NO FORMALIZADO: 1.n6 remite al art. 34.7.
  -- NO FORMALIZADO: 1.n7 permiso al Gobierno, no regulado para el caso.
  -- a2
  { id := "2.n1", modalidad := .obligacion,
    texto := "El trabajo nocturno tendrá una retribución específica",
    supuesto := fun s => s.trabajoNocturno,
    conducta := fun s => s.retribucionEspecifica },
  { id := "2.n2", modalidad := .efecto, excepcionDe := ["2.n1"],
    texto := "salvo que el salario se haya establecido atendiendo a que el trabajo sea nocturno por su propia naturaleza o se haya acordado la compensación de este trabajo por descansos",
    supuesto := fun s => (s.salarioAtiendeNocturnidad && L.naturalezaPropia) || s.compensacionPorDescansos,
    conducta := fun _ => true },
  -- a3
  -- NO FORMALIZADO: 3.n1 (definición de trabajo a turnos) depende de «según un cierto ritmo».
  { id := "3.n2", modalidad := .obligacion,
    texto := "se tendrá en cuenta la rotación de los mismos",
    supuesto := fun s => s.procesosContinuos24h,
    conducta := fun s => s.rotacionTurnos },
  { id := "3.n3", modalidad := .prohibicion,
    texto := "ningún trabajador esté en el de noche más de dos semanas consecutivas",
    supuesto := fun s => s.procesosContinuos24h,
    conducta := fun s => s.semanasConsecutivasNoche > 2 },
  { id := "3.n4", modalidad := .efecto, excepcionDe := ["3.n3"],
    texto := "salvo adscripción voluntaria",
    supuesto := fun s => s.procesosContinuos24h && s.adscripcionVoluntaria,
    conducta := fun _ => true },
  -- NO FORMALIZADO: 3.n5 permiso a las empresas, depende de «por la naturaleza de su actividad».
  -- a4
  { id := "4.n1", modalidad := .obligacion, destinatario := "Los trabajadores nocturnos y quienes trabajen a turnos",
    texto := "deberán gozar en todo momento de un nivel de protección en materia de salud y seguridad adaptado a la naturaleza de su trabajo, y equivalente al de los restantes trabajadores de la empresa",
    supuesto := fun s => s.trabajadoresNocturnosOTurnos,
    conducta := fun s => s.nivelProteccion && s.nivelEquivalente && L.adaptadoANaturaleza },
  { id := "4.n2", modalidad := .obligacion, destinatario := "El empresario",
    texto := "deberá garantizar que los trabajadores nocturnos que ocupe dispongan de una evaluación gratuita de su estado de salud, antes de su afectación a un trabajo nocturno y, posteriormente, a intervalos regulares",
    supuesto := fun s => s.trabajadoresNocturnos,
    conducta := fun s => s.evaluacionSalud && L.intervalosRegulares },
  { id := "4.n3", modalidad := .derecho, destinatario := "Los trabajadores nocturnos",
    texto := "tendrán derecho a ser destinados a un puesto de trabajo diurno que exista en la empresa y para el que sean profesionalmente aptos",
    supuesto := fun s => s.trabajadoresNocturnos && s.problemasSalud && L.ligadosAlTrabajoNocturno,
    conducta := fun s => s.puestoDiurnoExiste && s.puestoDiurnoAsignado && L.aptoProfesionalmente },
  -- NO FORMALIZADO: 4.n4 remite a los artículos 39 y 41.
  -- a5
  -- NO FORMALIZADO: 5.n1 depende de «el principio general de adaptación del trabajo a la persona».
  { id := "5.n2", modalidad := .obligacion,
    texto := "Dichas exigencias deberán ser tenidas particularmente en cuenta a la hora de determinar los periodos de descanso durante la jornada de trabajo",
    supuesto := fun s => s.organizaTrabajoSegunRitmo,
    conducta := fun s => s.descansosConsideranExigencias && L.particularmente }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- a1
example : veredictoConforme { esTrabajadorNocturno := true, horasDiariasPromedio := 9 } = .contradictorio := by decide +kernel
example : veredictoConforme { esTrabajadorNocturno := true, horasDiariasPromedio := 8 } = .robusto := by decide +kernel
example : veredictoConforme { recurreTrabajoNocturno := true, informoAutoridadLaboral := false } = .interpretativo := by decide +kernel

-- a2
example : veredictoConforme { trabajoNocturno := true, retribucionEspecifica := false } = .contradictorio := by decide +kernel
example : veredictoConforme { trabajoNocturno := true, retribucionEspecifica := true } = .robusto := by decide +kernel
example : veredictoConforme { trabajoNocturno := true, retribucionEspecifica := false, salarioAtiendeNocturnidad := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "2.n2" { trabajoNocturno := true, salarioAtiendeNocturnidad := true } = .interpretativo := by decide +kernel

-- a3
example : veredictoConforme { procesosContinuos24h := true, rotacionTurnos := false } = .contradictorio := by decide +kernel
example : veredictoConforme { procesosContinuos24h := true, rotacionTurnos := true, semanasConsecutivasNoche := 3 } = .contradictorio := by decide +kernel
example : veredictoConforme { procesosContinuos24h := true, rotacionTurnos := true, semanasConsecutivasNoche := 3, adscripcionVoluntaria := true } = .robusto := by decide +kernel

-- a4
example : veredictoConforme { trabajadoresNocturnosOTurnos := true, nivelProteccion := false } = .contradictorio := by decide +kernel
example : veredictoConforme { trabajadoresNocturnos := true, evaluacionSalud := false } = .contradictorio := by decide +kernel
example : veredictoConforme { trabajadoresNocturnos := true, evaluacionSalud := true, problemasSalud := true, puestoDiurnoExiste := true, puestoDiurnoAsignado := false } = .interpretativo := by decide +kernel

-- a5
example : veredictoConforme { organizaTrabajoSegunRitmo := true, descansosConsideranExigencias := false } = .contradictorio := by decide +kernel
example : veredictoConforme { organizaTrabajoSegunRitmo := true, descansosConsideranExigencias := true } = .interpretativo := by decide +kernel
example : veredictoConforme { organizaTrabajoSegunRitmo := false } = .robusto := by decide +kernel

end ET.A36
