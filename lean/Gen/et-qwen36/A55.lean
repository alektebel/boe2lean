import LexBOE
/-!
# ET art. 55 — Forma y efectos del despido disciplinario

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* El art. 55 no contiene términos abiertos: las remisiones al convenio colectivo, a la
  Constitución o a la ley tienen contenido determinado por el ordenamiento y no son
  discrecionales; «quede acreditado» y «motivos no relacionados» son hechos del caso.
  Por ello `Lectura := Unit` y los veredictos sólo pueden ser robustos o contradictorios.
-/

namespace ET.A55
open LexBOE

def mes : Nat := 30

/-- Sin términos abiertos: una sola lectura. -/
abbrev Lectura := Unit

/-- Hechos de una situación de despido disciplinario. -/
structure Caso where
  -- a55.1
  notificadoPorEscrito : Bool := true
  hechosFiguran : Bool := true
  fechaEfectosFigura : Bool := true
  convenioOtrasExigencias : Bool := false
  representanteLegalODelegado : Bool := false
  expedienteAperturado : Bool := false
  hayRestantesMiembros : Bool := false
  restantesOidos : Bool := true
  afiliadoSindical : Bool := false
  empresarioConoce : Bool := false
  audienciaPreviaDada : Bool := false
  -- a55.2
  nuevoDespido : Bool := false
  diasHastaNuevoDespido : Nat := 0
  salariosIntermediosPuestos : Bool := false
  altaSSMantenida : Bool := false
  -- a55.4
  incumplimientoAcreditado : Bool := false
  -- a55.5
  movilDiscriminatorio : Bool := false
  violacionDerechosFundamentales : Bool := false
  periodoSuspension : Bool := false
  preavisoFinalizaEnPeriodo : Bool := false
  trabajadoraEmbarazada : Bool := false
  solicitantePermisoOExcedencia : Bool := false
  victimaViolenciaGenero : Bool := false
  reintegrada : Bool := false
  diasDesdeNacimiento : Nat := 0
  seDeclaraProcedenciaMotivosNoRelacionados : Bool := false
  -- a55.7
  reclamaIndemnizacion : Bool := false
  deriving Repr

/-- La forma del despido se ajusta a lo establecido en el apartado 1. -/
def formaAjustada (s : Caso) : Bool :=
  s.notificadoPorEscrito && s.hechosFiguran && s.fechaEfectosFigura &&
  (!s.representanteLegalODelegado || s.expedienteAperturado) &&
  (!s.afiliadoSindical || !s.empresarioConoce || s.audienciaPreviaDada)

/-- El despido es nulo por alguna causa del apartado 5. La excepción de «motivos no
    relacionados» sólo cubre las letras a), b) y c), no la discriminación ni la violación
    de derechos fundamentales (5.n1). -/
def esNulo (s : Caso) : Bool :=
  s.movilDiscriminatorio || s.violacionDerechosFundamentales ||
  ((s.periodoSuspension || s.preavisoFinalizaEnPeriodo ||
    s.trabajadoraEmbarazada || s.solicitantePermisoOExcedencia ||
    s.victimaViolenciaGenero ||
    (s.reintegrada && s.diasDesdeNacimiento ≤ 12 * mes)) &&
   !s.seDeclaraProcedenciaMotivosNoRelacionados)

def normas (_L : Lectura) : Normas Caso := [
  -- a55.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "El despido deberá ser notificado por escrito al trabajador, haciendo figurar los hechos que lo motivan y la fecha en que tendrá efectos.",
    supuesto := fun _ => true,
    conducta := fun s => s.notificadoPorEscrito && s.hechosFiguran && s.fechaEfectosFigura },
  -- ref: convenio colectivo
  { id := "1.n2", modalidad := .permiso, destinatario := "el convenio colectivo",
    texto := "Por convenio colectivo podrán establecerse otras exigencias formales para el despido.",
    supuesto := fun _ => true,
    conducta := fun s => s.convenioOtrasExigencias },
  { id := "1.n3", modalidad := .obligacion,
    texto := "Cuando el trabajador fuera representante legal de los trabajadores o delegado sindical procederá la apertura de expediente contradictorio",
    supuesto := fun s => s.representanteLegalODelegado,
    conducta := fun s => s.expedienteAperturado },
  { id := "1.n4", modalidad := .obligacion,
    texto := "en el que serán oídos, además del interesado, los restantes miembros de la representación a que perteneciere, si los hubiese.",
    supuesto := fun s => s.representanteLegalODelegado && s.hayRestantesMiembros,
    conducta := fun s => s.restantesOidos },
  { id := "1.n5", modalidad := .obligacion, destinatario := "el empresario",
    texto := "Si el trabajador estuviera afiliado a un sindicato y al empresario le constase, deberá dar audiencia previa a los delegados sindicales de la sección sindical correspondiente a dicho sindicato.",
    supuesto := fun s => s.afiliadoSindical && s.empresarioConoce,
    conducta := fun s => s.audienciaPreviaDada },
  -- a55.2
  { id := "2.n1", modalidad := .permiso, destinatario := "el empresario",
    texto := "el empresario podrá realizar un nuevo despido en el que cumpla los requisitos omitidos en el precedente",
    supuesto := fun s => !formaAjustada s,
    conducta := fun s => s.nuevoDespido },
  { id := "2.n2", modalidad := .efecto,
    texto := "Dicho nuevo despido, que solo surtirá efectos desde su fecha",
    supuesto := fun s => s.nuevoDespido,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .obligacion,
    texto := "solo cabrá efectuarlo en el plazo de veinte días, a contar desde el siguiente al del primer despido.",
    supuesto := fun s => s.nuevoDespido,
    conducta := fun s => s.diasHastaNuevoDespido ≤ 20 },
  { id := "2.n4", modalidad := .obligacion, destinatario := "el empresario",
    texto := "el empresario pondrá a disposición del trabajador los salarios devengados en los días intermedios",
    supuesto := fun s => s.nuevoDespido,
    conducta := fun s => s.salariosIntermediosPuestos },
  { id := "2.n5", modalidad := .obligacion, destinatario := "el empresario",
    texto := "manteniéndole durante los mismos en alta en la Seguridad Social",
    supuesto := fun s => s.nuevoDespido,
    conducta := fun s => s.altaSSMantenida },
  -- a55.3
  { id := "3.n1", modalidad := .definicion,
    texto := "El despido será calificado como procedente, improcedente o nulo.",
    supuesto := fun _ => true,
    conducta := fun _ => true },
  -- a55.4. La forma defectuosa hace improcedente aun con incumplimiento acreditado: el
  -- texto solapa 4.n1 y 4.n2; se formalizan ambas consecuencias como efectos automáticos.
  { id := "4.n1", modalidad := .efecto,
    texto := "El despido se considerará procedente cuando quede acreditado el incumplimiento alegado por el empresario en su escrito de comunicación.",
    supuesto := fun s => s.incumplimientoAcreditado,
    conducta := fun _ => true },
  { id := "4.n2", modalidad := .efecto,
    texto := "Será improcedente en caso contrario o cuando en su forma no se ajustara a lo establecido en el apartado 1.",
    supuesto := fun s => !s.incumplimientoAcreditado || !formaAjustada s,
    conducta := fun _ => true },
  -- a55.5. ref: Constitución Española, ley
  { id := "5.n1", modalidad := .nulidad,
    texto := "Será nulo el despido que tenga por móvil alguna de las causas de discriminación prohibidas en la Constitución Española o en la ley, o bien se produzca con violación de derechos fundamentales y libertades públicas de la persona trabajadora.",
    supuesto := fun s => s.movilDiscriminatorio || s.violacionDerechosFundamentales,
    conducta := fun _ => true },
  -- ref: ET art. 45.1.d) y e), ET art. 48 bis
  { id := "5.n2", modalidad := .nulidad,
    texto := "El de las personas trabajadoras durante los periodos de suspensión del contrato de trabajo por nacimiento, adopción, guarda con fines de adopción, acogimiento, riesgo durante el embarazo, riesgo durante la lactancia natural a que se refiere el artículo 45.1.d) y e), disfrute del permiso parental a que se refiere el artículo 48 bis, o por enfermedades causadas por embarazo, parto o lactancia natural, o cuando se notifique la decisión en una fecha tal que el plazo de preaviso concedido finalice dentro de dichos periodos.",
    supuesto := fun s => s.periodoSuspension || s.preavisoFinalizaEnPeriodo,
    conducta := fun _ => true },
  -- ref: ET art. 37.3.b), 4, 5 y 6; ET art. 34.8; ET art. 46.3
  { id := "5.n3", modalidad := .nulidad,
    texto := "El de las trabajadoras embarazadas, desde la fecha de inicio del embarazo hasta el comienzo del periodo de suspensión a que se refiere la letra a); el de las personas trabajadoras que hayan solicitado uno de los permisos a los que se refieren los apartados 3.b), 4, 5 y 6 del artículo 37, o estén disfrutando de ellos, o hayan solicitado o estén disfrutando de las adaptaciones de jornada previstas en el artículo 34.8 o la excedencia prevista en el artículo 46.3; y el de las personas trabajadoras víctimas de violencia de género o de violencia sexual, por el ejercicio de su derecho a la tutela judicial efectiva o de los derechos reconocidos en esta ley para hacer efectiva su protección o su derecho a la asistencia social integral.",
    supuesto := fun s => s.trabajadoraEmbarazada || s.solicitantePermisoOExcedencia || s.victimaViolenciaGenero,
    conducta := fun _ => true },
  -- ref: ET art. 45.1.d)
  { id := "5.n4", modalidad := .nulidad,
    texto := "El de las personas trabajadoras después de haberse reintegrado al trabajo al finalizar los periodos de suspensión del contrato por nacimiento, adopción, guarda con fines de adopción o acogimiento, a que se refiere el artículo 45.1.d), siempre que no hubieran transcurrido más de doce meses desde la fecha del nacimiento, la adopción, la guarda con fines de adopción o el acogimiento.",
    supuesto := fun s => s.reintegrada && s.diasDesdeNacimiento ≤ 12 * mes,
    conducta := fun _ => true },
  -- NO FORMALIZADO: «Lo establecido en las letras anteriores será de aplicación» es una
  -- remisión declarativa ya cubierta por 5.n2–5.n4.
  { id := "5.n5", modalidad := .efecto, excepcionDe := ["5.n2", "5.n3", "5.n4"],
    texto := "salvo que, en esos casos, se declare la procedencia del despido por motivos no relacionados con el embarazo o con el ejercicio del derecho a los permisos y excedencia señalados.",
    supuesto := fun s => s.seDeclaraProcedenciaMotivosNoRelacionados,
    conducta := fun _ => true },
  -- a55.6
  { id := "6.n1", modalidad := .efecto,
    texto := "El despido nulo tendrá el efecto de la readmisión inmediata del trabajador, con abono de los salarios dejados de percibir.",
    supuesto := fun s => esNulo s,
    conducta := fun _ => true },
  -- a55.7
  { id := "7.n1", modalidad := .efecto,
    texto := "El despido procedente convalidará la extinción del contrato de trabajo que con aquel se produjo",
    supuesto := fun s => s.incumplimientoAcreditado,
    conducta := fun _ => true },
  { id := "7.n2", modalidad := .prohibicion,
    texto := "sin derecho a indemnización ni a salarios de tramitación",
    supuesto := fun s => s.incumplimientoAcreditado,
    conducta := fun s => s.reclamaIndemnizacion }
]

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto (fun (_L : Lectura) => conforme (normas _L) s)
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto (fun (_L : Lectura) => (efectos (normas _L) s).contains id)
def veredictoInfringe (id : String) (s : Caso) : Veredicto :=
  veredicto (fun (_L : Lectura) => (infracciones (normas _L) s).contains id)

/-! ## Casos de prueba -/

-- Apartado 1
example : veredictoConforme { notificadoPorEscrito := false } = .contradictorio := by decide +kernel
example : veredictoConforme { } = .robusto := by decide +kernel
example : veredictoConforme { representanteLegalODelegado := true } = .contradictorio := by decide +kernel
example : veredictoConforme { afiliadoSindical := true, empresarioConoce := true } = .contradictorio := by decide +kernel
example : veredictoConforme { afiliadoSindical := true } = .robusto := by decide +kernel

-- Apartado 2
example : veredictoInfringe "2.n3" { nuevoDespido := true, diasHastaNuevoDespido := 25 } = .robusto := by decide +kernel
example : veredictoInfringe "2.n3" { nuevoDespido := true, diasHastaNuevoDespido := 20 } = .contradictorio := by decide +kernel
example : veredictoInfringe "2.n4" { nuevoDespido := true } = .robusto := by decide +kernel
example : veredictoConforme { nuevoDespido := true, diasHastaNuevoDespido := 10, salariosIntermediosPuestos := true, altaSSMantenida := true } = .robusto := by decide +kernel
example : veredictoConforme { nuevoDespido := true, diasHastaNuevoDespido := 25 } = .contradictorio := by decide +kernel

-- Apartado 3 (la definicion nunca infringe ni produce efectos)
example : veredictoInfringe "3.n1" { } = .contradictorio := by decide +kernel
example : veredictoEfecto "3.n1" { incumplimientoAcreditado := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "3.n1" { movilDiscriminatorio := true } = .contradictorio := by decide +kernel

-- Apartado 4
example : veredictoEfecto "4.n1" { incumplimientoAcreditado := true } = .robusto := by decide +kernel
example : veredictoEfecto "4.n2" { incumplimientoAcreditado := false } = .robusto := by decide +kernel
example : veredictoEfecto "4.n2" { incumplimientoAcreditado := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "4.n2" { incumplimientoAcreditado := true, notificadoPorEscrito := false } = .robusto := by decide +kernel

-- Apartado 5
example : veredictoEfecto "5.n1" { movilDiscriminatorio := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n2" { periodoSuspension := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n3" { trabajadoraEmbarazada := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n4" { reintegrada := true, diasDesdeNacimiento := 6 * mes } = .robusto := by decide +kernel
example : veredictoEfecto "5.n4" { reintegrada := true, diasDesdeNacimiento := 13 * mes } = .contradictorio := by decide +kernel
example : veredictoEfecto "5.n2" { periodoSuspension := true, seDeclaraProcedenciaMotivosNoRelacionados := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "5.n5" { periodoSuspension := true, seDeclaraProcedenciaMotivosNoRelacionados := true } = .robusto := by decide +kernel

-- Apartado 6
example : veredictoEfecto "6.n1" { movilDiscriminatorio := true } = .robusto := by decide +kernel
example : veredictoEfecto "6.n1" { violacionDerechosFundamentales := true } = .robusto := by decide +kernel
example : veredictoEfecto "6.n1" { } = .contradictorio := by decide +kernel
example : veredictoEfecto "6.n1" { periodoSuspension := true, seDeclaraProcedenciaMotivosNoRelacionados := true } = .contradictorio := by decide +kernel

-- Apartado 7
example : veredictoEfecto "7.n1" { incumplimientoAcreditado := true } = .robusto := by decide +kernel
example : veredictoInfringe "7.n2" { incumplimientoAcreditado := true, reclamaIndemnizacion := true } = .robusto := by decide +kernel
example : veredictoInfringe "7.n2" { incumplimientoAcreditado := true, reclamaIndemnizacion := false } = .contradictorio := by decide +kernel
example : veredictoEfecto "7.n1" { } = .contradictorio := by decide +kernel

end ET.A55
