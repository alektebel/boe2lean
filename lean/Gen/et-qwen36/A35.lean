import LexBOE
/-!
# ET art. 35 — Horas extraordinarias

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Dinero en céntimos.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* «salvo lo previsto en el apartado 3» (a35.2): las horas de siniestros (3.n1) no se
  computan para el límite de 80; se resta en `horasComputables` (ver comentario en 2.n1).
-/

namespace ET.A35
open LexBOE

def mes : Nat := 30
def plazoDescanso : Nat := 4 * mes

/-- Hechos de una situación de horas extraordinarias. -/
structure Caso where
  horasExtraordinarias : Nat := 0          -- total en el año/periodo
  horasSiniestros : Nat := 0               -- exceso por siniestros/daños urgentes
  horasCompensadasDescanso : Nat := 0      -- HE compensadas con descanso en plazo
  convenioColectivo : Bool := false
  contratoIndividual : Bool := false
  pactoCompensacion : Bool := false        -- «pacto al respecto» (abono o descanso)
  optaAbono : Bool := false                -- true = abonar, false = descanso
  cuantiaFijada : Nat := 0                 -- céntimos por HE
  valorHoraOrdinaria : Nat := 0            -- céntimos
  compensadasConDescanso : Bool := false
  diasHastaCompensar : Nat := 0
  abonadas : Bool := false
  jornadaAnualTrabajador : Nat := 0
  jornadaAnualGeneralEmpresa : Nat := 0
  prestacionVoluntaria : Bool := true
  pactoRealizacion : Bool := false         -- realización pactada en convenio/contrato
  registroDiario : Bool := true
  totalizacionPeriodo : Bool := true
  copiaResumenEntregada : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a35.1 «la cuantía que se fije»: ¿es la cuantía fijada por convenio o contrato la válida? -/
  cuantiaFijadaValida : Bool
  /-- a35.3 «otros daños extraordinarios y urgentes»: ¿el daño cumple el requisito? -/
  otrosDanios : Bool
  /-- a35.2 «en la misma proporción que exista entre tales jornadas»: ¿la reducción es proporcional? -/
  proporcionJornadas : Bool
  /-- a35.2 «El Gobierno podrá suprimir o reducir…»: ¿ejerce el Gobierno esa facultad? -/
  gobiernoActua : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

/-- HE computables para el límite anual: se restan las de siniestros (si «otros daños» se
cumple) y las ya compensadas con descanso en plazo. -/
def horasComputables (L : Lectura) (s : Caso) : Nat :=
  s.horasExtraordinarias
    - (if L.otrosDanios then s.horasSiniestros else 0)
    - (if s.compensadasConDescanso && s.diasHastaCompensar ≤ plazoDescanso
       then s.horasCompensadasDescanso else 0)

/-- Máximo anual de HE: 80, reducido proporcionalmente si la jornada del trabajador es
inferior a la general de la empresa y la lectura «proporcional» se cumple. -/
def maximoAnual (L : Lectura) (s : Caso) : Nat :=
  if s.jornadaAnualTrabajador < s.jornadaAnualGeneralEmpresa && s.jornadaAnualGeneralEmpresa > 0 then
    if L.proporcionJornadas
      then proporcional 80 s.jornadaAnualTrabajador s.jornadaAnualGeneralEmpresa
      else 80
  else 80

def normas (L : Lectura) : Normas Caso := [
  -- a35.1
  { id := "1.n1", modalidad := .definicion,
    texto := "Tendrán la consideración de horas extraordinarias aquellas horas de trabajo que se realicen sobre la duración máxima de la jornada ordinaria de trabajo",
    supuesto := fun s => s.horasExtraordinarias > 0, conducta := fun _ => true },
  -- ref: ET art. 34 (jornada ordinaria)
  { id := "1.n2", modalidad := .obligacion, destinatario := "convenio colectivo o contrato individual",
    texto := "Mediante convenio colectivo o, en su defecto, contrato individual, se optará entre abonar las horas extraordinarias en la cuantía que se fije, que en ningún caso podrá ser inferior al valor de la hora ordinaria, o compensarlas por tiempos equivalentes de descanso retribuido",
    supuesto := fun s => s.horasExtraordinarias > 0 && (s.convenioColectivo || s.contratoIndividual),
    conducta := fun s => s.pactoCompensacion },
  { id := "1.n3", modalidad := .prohibicion,
    texto := "en ningún caso podrá ser inferior al valor de la hora ordinaria",
    supuesto := fun s => s.pactoCompensacion && s.optaAbono && L.cuantiaFijadaValida,
    conducta := fun s => s.cuantiaFijada < s.valorHoraOrdinaria },
  { id := "1.n4", modalidad := .obligacion,
    texto := "En ausencia de pacto al respecto, se entenderá que las horas extraordinarias realizadas deberán ser compensadas mediante descanso dentro de los cuatro meses siguientes a su realización",
    supuesto := fun s => s.horasExtraordinarias > 0 && !s.pactoCompensacion,
    conducta := fun s => s.compensadasConDescanso && s.diasHastaCompensar ≤ plazoDescanso },
  -- a35.2
  -- «salvo lo previsto en el apartado 3»: las horas de siniestros (3.n1) no se computan;
  -- se resta en `horasComputables` (aproximación del formalizador).
  { id := "2.n1", modalidad := .prohibicion,
    texto := "El número de horas extraordinarias no podrá ser superior a ochenta al año",
    supuesto := fun s => horasComputables L s > maximoAnual L s,
    conducta := fun s => horasComputables L s > maximoAnual L s },
  { id := "2.n2", modalidad := .efecto, destinatario := "los trabajadores",
    texto := "el número máximo anual de horas extraordinarias se reducirá en la misma proporción que exista entre tales jornadas",
    supuesto := fun s => s.jornadaAnualTrabajador < s.jornadaAnualGeneralEmpresa && s.jornadaAnualGeneralEmpresa > 0,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .definicion,
    texto := "no se computarán las horas extraordinarias que hayan sido compensadas mediante descanso dentro de los cuatro meses siguientes a su realización",
    supuesto := fun s => s.compensadasConDescanso && s.diasHastaCompensar ≤ plazoDescanso,
    conducta := fun _ => true },
  { id := "2.n4", modalidad := .permiso, destinatario := "El Gobierno",
    texto := "El Gobierno podrá suprimir o reducir el número máximo de horas extraordinarias por tiempo determinado",
    supuesto := fun _ => L.gobiernoActua, conducta := fun _ => true },
  -- a35.3
  { id := "3.n1", modalidad := .efecto,
    texto := "No se tendrá en cuenta, a efectos de la duración máxima de la jornada ordinaria laboral, ni para el cómputo del número máximo de las horas extraordinarias autorizadas, el exceso de las trabajadas para prevenir o reparar siniestros y otros daños extraordinarios y urgentes",
    supuesto := fun s => s.horasSiniestros > 0 && L.otrosDanios, conducta := fun _ => true },
  { id := "3.n2", modalidad := .derecho,
    texto := "sin perjuicio de su compensación como horas extraordinarias",
    supuesto := fun s => s.horasSiniestros > 0,
    conducta := fun s => s.abonadas || s.compensadasConDescanso },
  -- a35.4
  { id := "4.n1", modalidad := .derecho,
    texto := "La prestación de trabajo en horas extraordinarias será voluntaria",
    supuesto := fun s => s.horasExtraordinarias > 0, conducta := fun s => s.prestacionVoluntaria },
  { id := "4.n2", modalidad := .efecto, excepcionDe := ["4.n1"],
    texto := "salvo que su realización se haya pactado en convenio colectivo o contrato individual de trabajo, dentro de los límites del apartado 2",
    supuesto := fun s => s.pactoRealizacion && s.horasExtraordinarias ≤ maximoAnual L s,
    conducta := fun _ => true },
  -- a35.5
  { id := "5.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la jornada de cada trabajador se registrará día a día",
    supuesto := fun _ => true, conducta := fun s => s.registroDiario },
  { id := "5.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "se totalizará en el periodo fijado para el abono de las retribuciones",
    supuesto := fun _ => true, conducta := fun s => s.totalizacionPeriodo },
  { id := "5.n3", modalidad := .obligacion, destinatario := "la empresa",
    texto := "entregando copia del resumen al trabajador en el recibo correspondiente",
    supuesto := fun _ => true, conducta := fun s => s.copiaResumenEntregada }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- Apartado 1
example : veredictoConforme
    { horasExtraordinarias := 10, convenioColectivo := true, pactoCompensacion := true,
      optaAbono := true, cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .robusto := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 10, convenioColectivo := true, pactoCompensacion := true,
      optaAbono := true, cuantiaFijada := 500, valorHoraOrdinaria := 800 }
    = .interpretativo := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 10, pactoCompensacion := false, compensadasConDescanso := false }
    = .contradictorio := by decide +kernel

-- Apartado 2
example : veredictoConforme
    { horasExtraordinarias := 100, convenioColectivo := true, pactoCompensacion := true,
      optaAbono := true, cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .contradictorio := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 100, horasSiniestros := 30, abonadas := true,
      convenioColectivo := true, pactoCompensacion := true, optaAbono := true,
      cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .interpretativo := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 50, jornadaAnualTrabajador := 400, jornadaAnualGeneralEmpresa := 800,
      convenioColectivo := true, pactoCompensacion := true, optaAbono := true,
      cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .interpretativo := by decide +kernel

-- Apartado 3
example : veredictoEfecto "3.n1"
    { horasExtraordinarias := 10, horasSiniestros := 10, convenioColectivo := true,
      pactoCompensacion := true, optaAbono := true, cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .interpretativo := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 10, horasSiniestros := 10, abonadas := false,
      compensadasConDescanso := false, convenioColectivo := true, pactoCompensacion := true,
      optaAbono := true, cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .contradictorio := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 10, horasSiniestros := 10, abonadas := true,
      convenioColectivo := true, pactoCompensacion := true, optaAbono := true,
      cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .robusto := by decide +kernel

-- Apartado 4
example : veredictoConforme
    { horasExtraordinarias := 10, prestacionVoluntaria := false, pactoRealizacion := false,
      convenioColectivo := true, pactoCompensacion := true, optaAbono := true,
      cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .contradictorio := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 10, prestacionVoluntaria := true, convenioColectivo := true,
      pactoCompensacion := true, optaAbono := true, cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .robusto := by decide +kernel

example : veredictoConforme
    { horasExtraordinarias := 10, prestacionVoluntaria := false, pactoRealizacion := true,
      convenioColectivo := true, pactoCompensacion := true, optaAbono := true,
      cuantiaFijada := 1000, valorHoraOrdinaria := 800 }
    = .robusto := by decide +kernel

-- Apartado 5
example : veredictoConforme { registroDiario := false } = .contradictorio := by decide +kernel
example : veredictoConforme { totalizacionPeriodo := false } = .contradictorio := by decide +kernel
example : veredictoConforme { copiaResumenEntregada := false } = .contradictorio := by decide +kernel

end ET.A35
