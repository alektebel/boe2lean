import LexBOE
/-!
# ET art. 37 — Descanso semanal, fiestas y permisos

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Sólo se formalizan las reglas decidibles y relevantes para los casos de prueba; las
  remisiones a otros artículos/leyes se comentan y no se formalizan.
-/

namespace ET.A37
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación del art. 37. -/
structure Caso where
  -- a1
  descansoSemanal : Bool := true
  menorDeEdad : Bool := false
  descansoMenorDias : Nat := 0
  -- a2
  fiestasAno : Nat := 0
  fiestasLocales : Nat := 0
  fiestasNacionalesRespetadas : Bool := true
  ccaaAnade : Bool := false
  -- a3
  ausencia : Bool := false
  aviso : Bool := false
  ausenciaMatrimonio : Bool := false
  diasMatrimonio : Nat := 0
  enfermedadGraveFam : Bool := false
  diasEnfermedad : Nat := 0
  duelo : Bool := false
  desplazamiento : Bool := false
  diasDuelo : Nat := 0
  pctHorasDeber : Nat := 0
  excedencia : Bool := false
  -- a4
  nacimiento : Bool := false
  lactanteMenor9 : Bool := true
  permisoLactante : Bool := false
  horasLactante : Nat := 0
  multiples : Bool := false
  transfiere : Bool := false
  -- a5
  nacimientoPrematuro : Bool := false
  hospitalizado : Bool := false
  ausenciaHora : Bool := false
  reduccionHoras : Nat := 0
  -- a6
  guardaLegal : Bool := false
  reduccionOctavos : Nat := 0
  enfermedadGraveHijo : Bool := false
  hijoEdad : Nat := 0
  discapacidad65 : Bool := false
  -- a7
  concrecionPorTrabajador : Bool := true
  solicitaReduccion : Bool := false
  preavisoDias : Nat := 0
  fuerzaMayor : Bool := false
  -- a8
  victima : Bool := false
  reduccionVictima : Bool := false
  solicitaDistancia : Bool := false
  compatiblePuesto : Bool := true
  -- a9
  urgenciaFamiliar : Bool := false
  ausenciaFuerzaMayor : Bool := false
  retribucion : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «un suficiente número de fiestas nacionales» -/
  suficienteNumero : Bool
  /-- a3 «previo aviso y justificación» -/
  justificacion : Bool
  /-- a3.b «enfermedad graves» -/
  enfermedadGrave3 : Bool
  /-- a4 «se incrementará proporcionalmente» -/
  proporcionalmente : Bool
  /-- a6 «cáncer u otra enfermedad grave» -/
  enfermedadGrave6 : Bool
  /-- a9 «motivos familiares urgentes» -/
  motivosUrgentes : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
    [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "tendrán derecho a un descanso mínimo semanal",
    supuesto := fun _ => true, conducta := fun s => s.descansoSemanal },
  { id := "1.n2", modalidad := .efecto,
    texto := "La duración del descanso semanal de los menores de dieciocho años será, como mínimo, de dos días ininterrumpidos",
    supuesto := fun s => s.menorDeEdad, conducta := fun s => s.descansoMenorDias >= 2 },
  -- NO FORMALIZADO: «como regla general, comprenderá la tarde del sábado…» (término abierto
  -- sin consecuencia deóntica propia) y la remisión al art. 34.7 ET.
  -- ref: ET art. 34.7
  -- apartado 2
  { id := "2.n1", modalidad := .definicion,
    texto := "tendrán carácter retribuido y no recuperable",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "2.n2", modalidad := .prohibicion,
    texto := "no podrán exceder de catorce al año",
    supuesto := fun _ => true, conducta := fun s => s.fiestasAno > 14 },
  { id := "2.n3", modalidad := .obligacion,
    texto := "dos serán locales",
    supuesto := fun s => s.fiestasAno >= 2, conducta := fun s => s.fiestasLocales >= 2 },
  { id := "2.n4", modalidad := .obligacion,
    texto := "se respetarán como fiestas de ámbito nacional las de la Natividad del Señor, Año Nuevo, 1 de mayo, como Fiesta del Trabajo, y 12 de octubre, como Fiesta Nacional de España",
    supuesto := fun _ => true, conducta := fun s => s.fiestasNacionalesRespetadas },
  { id := "2.n6", modalidad := .permiso, destinatario := "alguna comunidad autónoma",
    excepcionDe := ["2.n2"],
    texto := "podrá, en el año que así ocurra, añadir una fiesta más, con carácter de recuperable, al máximo de catorce",
    supuesto := fun s => s.ccaaAnade && L.suficienteNumero, conducta := fun s => s.fiestasAno > 14 },
  -- apartado 3
  { id := "3.n1", modalidad := .derecho, destinatario := "La persona trabajadora",
    texto := "podrá ausentarse del trabajo, con derecho a remuneración",
    supuesto := fun s => s.ausencia, conducta := fun s => s.aviso && L.justificacion },
  { id := "3.n2", modalidad := .permiso,
    texto := "Quince días naturales en caso de matrimonio o registro de pareja de hecho",
    supuesto := fun s => s.ausenciaMatrimonio, conducta := fun s => s.diasMatrimonio <= 15 },
  { id := "3.n3", modalidad := .permiso,
    texto := "Cinco días por accidente o enfermedad graves",
    supuesto := fun s => s.enfermedadGraveFam && L.enfermedadGrave3,
    conducta := fun s => s.diasEnfermedad <= 5 },
  { id := "3.n4", modalidad := .efecto,
    texto := "Estos tres días laborables se ampliarán en dos más cuando la persona trabajadora necesite hacer un desplazamiento por tal motivo",
    supuesto := fun s => s.duelo && s.desplazamiento, conducta := fun s => s.diasDuelo >= 5 },
  { id := "3.n5", modalidad := .permiso, destinatario := "la empresa",
    texto := "podrá la empresa pasar al trabajador afectado a la situación de excedencia regulada en el artículo 46.1",
    supuesto := fun s => s.pctHorasDeber > 20, conducta := fun s => s.excedencia },
  -- ref: ET art. 46.1
  -- apartado 4
  { id := "4.n1", modalidad := .derecho, destinatario := "las personas trabajadoras",
    texto := "tendrán derecho a una hora de ausencia del trabajo",
    supuesto := fun s => s.nacimiento && s.lactanteMenor9,
    conducta := fun s => s.permisoLactante && s.horasLactante >= 1 },
  { id := "4.n2", modalidad := .efecto,
    texto := "La duración del permiso se incrementará proporcionalmente en los casos de nacimiento, adopción, guarda con fines de adopción o acogimiento múltiples",
    supuesto := fun s => s.multiples, conducta := fun s => s.horasLactante >= 2 && L.proporcionalmente },
  { id := "4.n3", modalidad := .prohibicion,
    texto := "sin que pueda transferirse su ejercicio a la otra persona progenitora, adoptante, guardadora o acogedora",
    supuesto := fun _ => true, conducta := fun s => s.transfiere },
  -- ref: ET art. 45.1.d)
  -- apartado 5
  { id := "5.n1", modalidad := .derecho, destinatario := "Las personas trabajadoras",
    texto := "tendrán derecho a ausentarse del trabajo durante una hora",
    supuesto := fun s => s.nacimientoPrematuro || s.hospitalizado,
    conducta := fun s => s.ausenciaHora },
  { id := "5.n2", modalidad := .derecho,
    texto := "tendrán derecho a reducir su jornada de trabajo hasta un máximo de dos horas",
    supuesto := fun s => s.nacimientoPrematuro || s.hospitalizado,
    conducta := fun s => s.reduccionHoras <= 2 },
  -- apartado 6
  { id := "6.n1", modalidad := .derecho,
    texto := "tendrá derecho a una reducción de la jornada de trabajo diaria",
    supuesto := fun s => s.guardaLegal,
    conducta := fun s => s.reduccionOctavos >= 1 && s.reduccionOctavos <= 4 },
  { id := "6.n2", modalidad := .derecho,
    destinatario := "El progenitor, guardador con fines de adopción o acogedor permanente",
    texto := "tendrá derecho a una reducción de la jornada de trabajo, con la disminución proporcional del salario de, al menos, la mitad de la duración de aquella",
    supuesto := fun s => s.enfermedadGraveHijo,
    conducta := fun s => s.reduccionOctavos >= 4 && L.enfermedadGrave6 },
  { id := "6.n3", modalidad := .efecto,
    texto := "se mantendrá el derecho a la reducción de jornada hasta que el causante cumpla 26 años",
    supuesto := fun s => s.discapacidad65, conducta := fun s => s.hijoEdad < 26 },
  -- apartado 7
  { id := "7.n1", modalidad := .derecho, destinatario := "la persona trabajadora",
    texto := "corresponderán a la persona trabajadora dentro de su jornada ordinaria",
    supuesto := fun _ => true, conducta := fun s => s.concrecionPorTrabajador },
  { id := "7.n2", modalidad := .obligacion, destinatario := "La persona trabajadora",
    texto := "deberá preavisar al empresario con una antelación de quince días",
    supuesto := fun s => s.solicitaReduccion,
    conducta := fun s => s.preavisoDias >= 15 || s.fuerzaMayor },
  -- apartado 8
  { id := "8.n1", modalidad := .derecho, destinatario := "Las personas trabajadoras",
    texto := "tendrán derecho, para hacer efectiva su protección o su derecho a la asistencia social integral, a la reducción de la jornada de trabajo con disminución proporcional del salario",
    supuesto := fun s => s.victima, conducta := fun s => s.reduccionVictima },
  { id := "8.n2", modalidad := .derecho,
    texto := "También tendrán derecho a realizar su trabajo total o parcialmente a distancia",
    supuesto := fun s => s.victima && s.solicitaDistancia, conducta := fun s => s.compatiblePuesto },
  -- apartado 9
  { id := "9.n1", modalidad := .derecho, destinatario := "La persona trabajadora",
    texto := "tendrá derecho a ausentarse del trabajo por causa de fuerza mayor",
    supuesto := fun s => s.urgenciaFamiliar,
    conducta := fun s => s.ausenciaFuerzaMayor && L.motivosUrgentes },
  { id := "9.n2", modalidad := .derecho, destinatario := "Las personas trabajadoras",
    texto := "tendrán derecho a que sean retribuidas las horas de ausencia por las causas previstas en el presente apartado equivalentes a cuatro días al año",
    supuesto := fun s => s.ausenciaFuerzaMayor, conducta := fun s => s.retribucion }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- apartado 1
example : veredictoConforme { descansoSemanal := false } = .contradictorio := by decide +kernel
example : veredictoConforme { descansoSemanal := true } = .robusto := by decide +kernel
example : veredictoEfecto "1.n2" { menorDeEdad := true, descansoMenorDias := 2 } = .robusto := by decide +kernel

-- apartado 2
example : veredictoConforme { fiestasAno := 15 } = .contradictorio := by decide +kernel
example : veredictoConforme { fiestasAno := 14, fiestasLocales := 2, fiestasNacionalesRespetadas := true } = .robusto := by decide +kernel
example : veredictoConforme { ccaaAnade := true, fiestasAno := 15, fiestasLocales := 2 } = .interpretativo := by decide +kernel

-- apartado 3
example : veredictoConforme { ausencia := true, aviso := false } = .contradictorio := by decide +kernel
example : veredictoConforme { ausencia := true, aviso := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "3.n4" { duelo := true, desplazamiento := true, diasDuelo := 5 } = .robusto := by decide +kernel

-- apartado 4
example : veredictoConforme { nacimiento := true, permisoLactante := false } = .contradictorio := by decide +kernel
example : veredictoConforme { nacimiento := true, permisoLactante := true, horasLactante := 1 } = .robusto := by decide +kernel
example : veredictoEfecto "4.n2" { multiples := true, horasLactante := 2 } = .interpretativo := by decide +kernel

-- apartado 5
example : veredictoConforme { nacimientoPrematuro := true, ausenciaHora := false } = .contradictorio := by decide +kernel
example : veredictoConforme { hospitalizado := true, ausenciaHora := true, reduccionHoras := 2 } = .robusto := by decide +kernel
example : veredictoConforme { hospitalizado := true, ausenciaHora := true, reduccionHoras := 3 } = .contradictorio := by decide +kernel

-- apartado 6
example : veredictoConforme { guardaLegal := true, reduccionOctavos := 0 } = .contradictorio := by decide +kernel
example : veredictoConforme { guardaLegal := true, reduccionOctavos := 4 } = .robusto := by decide +kernel
example : veredictoConforme { enfermedadGraveHijo := true, reduccionOctavos := 4, hijoEdad := 10 } = .interpretativo := by decide +kernel

-- apartado 7
example : veredictoConforme { solicitaReduccion := true, preavisoDias := 0 } = .contradictorio := by decide +kernel
example : veredictoConforme { solicitaReduccion := true, preavisoDias := 15 } = .robusto := by decide +kernel
example : veredictoConforme { solicitaReduccion := true, preavisoDias := 0, fuerzaMayor := true } = .robusto := by decide +kernel

-- apartado 8
example : veredictoConforme { victima := true, reduccionVictima := false } = .contradictorio := by decide +kernel
example : veredictoConforme { victima := true, reduccionVictima := true } = .robusto := by decide +kernel
example : veredictoConforme { victima := true, solicitaDistancia := true, compatiblePuesto := false } = .contradictorio := by decide +kernel

-- apartado 9
example : veredictoConforme { urgenciaFamiliar := true, ausenciaFuerzaMayor := false } = .contradictorio := by decide +kernel
example : veredictoConforme { urgenciaFamiliar := true, ausenciaFuerzaMayor := true } = .interpretativo := by decide +kernel
example : veredictoConforme { ausenciaFuerzaMayor := true, retribucion := false } = .contradictorio := by decide +kernel

end ET.A37
