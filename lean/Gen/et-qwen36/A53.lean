import LexBOE
/-!
# ET art. 53 — Forma y efectos de la extinción por causas objetivas

Modelado:
* Dinero en céntimos. La indemnización se calcula en días de salario (20 días por año,
  prorrateo por meses, máximo 12 mensualidades = 240 días).
* «Mes» como aproximación del formalizador (30 días); los periodos de suspensión, los
  permisos y las causas de nulidad se toman como hechos Bool, sin recomponer sus supuestos
  legales (ref: ET art. 45.1.d) y e), 48 bis, 37, 34.8, 46.3, 52.c).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A53
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de extinción por causas objetivas. -/
structure Caso where
  -- a1
  decisionExtintiva : Bool := true
  comunicacionEscrita : Bool := true
  causaEconomica : Bool := false          -- decisión fundada en el art. 52.c)
  noPuedePagar : Bool := false            -- por la situación económica no puede disponerla
  constaEnComunicacion : Bool := false    -- lo hace constar en la comunicación escrita
  decisionEfectiva : Bool := false        -- la decisión ya tiene efectividad
  aniosServicio : Nat := 0
  mesesServicio : Nat := 0
  salarioDiario : Centimos := 0
  indemnizacionOfrecida : Centimos := 0
  preavisoConcedido : Bool := true
  copiaRepresentacionLegal : Bool := false
  -- a2
  enPeriodoPreaviso : Bool := false
  licenciaConcedida : Bool := true
  retribucionMantenida : Bool := true
  -- a3
  recurso : Bool := false
  -- a4
  movilDiscriminatorio : Bool := false
  violacionDerechosFundamentales : Bool := false
  suspensionProtegida : Bool := false     -- nacimiento, adopción, riesgo, permiso parental…
  preavisoFinalizaEnSuspension : Bool := false
  embarazada : Bool := false
  permisosSolicitados : Bool := false     -- art. 37, adaptaciones 34.8, excedencia 46.3
  violenciaGenero : Bool := false
  reintegradoReciente : Bool := false
  mesesDesdeReintegracion : Nat := 0
  errorCalculoIndemnizacion : Bool := false
  declaracionOficio : Bool := false       -- la autoridad judicial declara de oficio
  -- a5
  declaracionJudicial : Bool := false
  procedenciaDeclarada : Bool := false
  improcedenciaDeclarada : Bool := false
  readmision : Bool := false
  reintegroIndemnizacion : Bool := false
  compensacionEconomica : Bool := false
  deriving Repr

/-- Indemnización legal: 20 días de salario por año de servicio, prorrateando los meses
inferiores al año, con máximo de doce mensualidades (240 días). -/
def indemnizacionLegal (s : Caso) : Nat :=
  let dias := 20 * s.salarioDiario * (12 * s.aniosServicio + s.mesesServicio) / 12
  min dias (240 * s.salarioDiario)

/-- Supuestos protegidos de las letras a), b) y c) del «será también nula». -/
def protegido (s : Caso) : Bool :=
  s.suspensionProtegida || s.preavisoFinalizaEnSuspension || s.embarazada ||
    s.permisosSolicitados || s.violenciaGenero ||
    (s.reintegradoReciente && s.mesesDesdeReintegracion <= 12)

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.b «con alegación de causa económica … y como consecuencia de tal situación
  económica»: ¿la situación alegada es jurídicamente una situación económica? -/
  causaEconomica : Bool
  /-- a4 «salvo que, en esos casos, se declare la procedencia de la decisión extintiva por
  motivos no relacionados con el embarazo o con el ejercicio del derecho a los permisos y
  excedencia señalados». -/
  motivosNoRelacionados : Bool
  /-- a4 «deberá acreditarse suficientemente que la causa objetiva que sustenta el despido
  requiere concretamente la extinción del contrato de la persona referida». -/
  acreditacionSuficiente : Bool
  /-- a4 «el error excusable en el cálculo de la indemnización». -/
  errorExcusable : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a =>
    [true, false].flatMap fun b =>
      [true, false].flatMap fun c =>
        [true, false].map fun d => ⟨a, b, c, d⟩

-- NO FORMALIZADO: el enunciado del apartado 1 («La adopción del acuerdo de extinción …
-- exige la observancia de los requisitos siguientes») es una meta-regla que sólo anuncia
-- los requisitos formalizados en 1.n1–1.n6; no añade conducta propia.

def normas (L : Lectura) : Normas Caso := [
  -- a1.a
  { id := "1.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "Comunicación escrita al trabajador expresando la causa.",
    supuesto := fun s => s.decisionExtintiva, conducta := fun s => s.comunicacionEscrita },
  -- a1.b
  { id := "1.n2", modalidad := .obligacion, destinatario := "el empresario",
    texto := "Poner a disposición del trabajador, simultáneamente a la entrega de la comunicación escrita, la indemnización de veinte días por año de servicio, prorrateándose por meses los periodos de tiempo inferiores a un año y con un máximo de doce mensualidades.",
    supuesto := fun s => s.decisionExtintiva,
    conducta := fun s => s.indemnizacionOfrecida >= indemnizacionLegal s },
  -- ref: ET art. 52.c)
  { id := "1.n3", modalidad := .permiso, destinatario := "el empresario",
    excepcionDe := ["1.n2"],
    texto := "el empresario, haciéndolo constar en la comunicación escrita, podrá dejar de hacerlo",
    supuesto := fun s => s.causaEconomica && L.causaEconomica && s.noPuedePagar && s.constaEnComunicacion,
    conducta := fun s => s.indemnizacionOfrecida < indemnizacionLegal s },
  { id := "1.n4", modalidad := .derecho, destinatario := "el trabajador",
    texto := "derecho del trabajador de exigir de aquel su abono cuando tenga efectividad la decisión extintiva",
    supuesto := fun s => s.causaEconomica && s.noPuedePagar && s.decisionEfectiva,
    conducta := fun s => s.indemnizacionOfrecida >= indemnizacionLegal s },
  -- a1.c
  { id := "1.n5", modalidad := .obligacion, destinatario := "el empresario",
    texto := "Concesión de un plazo de preaviso de quince días, computado desde la entrega de la comunicación personal al trabajador hasta la extinción del contrato de trabajo.",
    supuesto := fun s => s.decisionExtintiva, conducta := fun s => s.preavisoConcedido },
  { id := "1.n6", modalidad := .obligacion, destinatario := "la representación legal de los trabajadores",
    texto := "del escrito de preaviso se dará copia a la representación legal de los trabajadores para su conocimiento.",
    supuesto := fun s => s.causaEconomica, conducta := fun s => s.copiaRepresentacionLegal },
  -- a2
  { id := "2.n1", modalidad := .derecho,
    destinatario := "el trabajador, o su representante legal si se trata de una persona con discapacidad que lo tuviera",
    texto := "tendrá derecho, sin pérdida de su retribución, a una licencia de seis horas semanales con el fin de buscar nuevo empleo.",
    supuesto := fun s => s.enPeriodoPreaviso,
    conducta := fun s => s.licenciaConcedida && s.retribucionMantenida },
  -- a3
  { id := "3.n1", modalidad := .permiso,
    texto := "Contra la decisión extintiva podrá recurrir como si se tratase de despido disciplinario.",
    supuesto := fun s => s.decisionExtintiva, conducta := fun s => s.recurso },
  -- a4
  { id := "4.n1", modalidad := .nulidad,
    texto := "la decisión extintiva será nula",
    supuesto := fun s => s.movilDiscriminatorio || s.violacionDerechosFundamentales,
    conducta := fun s => s.decisionExtintiva },
  { id := "4.n2", modalidad := .obligacion, destinatario := "la autoridad judicial",
    texto := "debiendo la autoridad judicial hacer tal declaración de oficio.",
    supuesto := fun s => s.movilDiscriminatorio || s.violacionDerechosFundamentales,
    conducta := fun s => s.declaracionOficio },
  -- ref: ET art. 45.1.d) y e), ET art. 48 bis
  { id := "4.n3", modalidad := .nulidad,
    texto := "Será también nula la decisión extintiva",
    supuesto := fun s => s.suspensionProtegida, conducta := fun s => s.decisionExtintiva },
  { id := "4.n4", modalidad := .nulidad,
    texto := "cuando se notifique la decisión en una fecha tal que el plazo de preaviso concedido finalice dentro de dichos periodos.",
    supuesto := fun s => s.preavisoFinalizaEnSuspension, conducta := fun s => s.decisionExtintiva },
  { id := "4.n5", modalidad := .nulidad,
    texto := "El de las trabajadoras embarazadas, desde la fecha de inicio del embarazo hasta el comienzo del periodo de suspensión",
    supuesto := fun s => s.embarazada, conducta := fun s => s.decisionExtintiva },
  -- ref: ET art. 37, ET art. 34.8, ET art. 46.3
  { id := "4.n6", modalidad := .nulidad,
    texto := "el de las personas trabajadoras que hayan solicitado uno de los permisos a los que se refieren los apartados 3.b), 4, 5 y 6 del artículo 37, o estén disfrutando de ellos",
    supuesto := fun s => s.permisosSolicitados, conducta := fun s => s.decisionExtintiva },
  { id := "4.n7", modalidad := .nulidad,
    texto := "el de las personas trabajadoras víctimas de violencia de género o de violencia sexual",
    supuesto := fun s => s.violenciaGenero, conducta := fun s => s.decisionExtintiva },
  { id := "4.n8", modalidad := .nulidad,
    texto := "El de las personas trabajadoras después de haberse reintegrado al trabajo al finalizar los periodos de suspensión del contrato",
    supuesto := fun s => s.reintegradoReciente && s.mesesDesdeReintegracion <= 12,
    conducta := fun s => s.decisionExtintiva },
  { id := "4.n9", modalidad := .efecto,
    excepcionDe := ["4.n3", "4.n4", "4.n5", "4.n6", "4.n7", "4.n8"],
    texto := "salvo que, en esos casos, se declare la procedencia de la decisión extintiva por motivos no relacionados con el embarazo o con el ejercicio del derecho a los permisos y excedencia señalados.",
    supuesto := fun s => L.motivosNoRelacionados && L.acreditacionSuficiente,
    conducta := fun _ => true },
  { id := "4.n10", modalidad := .obligacion,
    texto := "deberá acreditarse suficientemente que la causa objetiva que sustenta el despido requiere concretamente la extinción del contrato de la persona referida.",
    supuesto := fun s => protegido s && L.motivosNoRelacionados,
    conducta := fun _ => L.acreditacionSuficiente },
  { id := "4.n11", modalidad := .obligacion, destinatario := "el empresario",
    texto := "la obligación del empresario de abonar los salarios correspondientes a dicho periodo o al pago de la indemnización en la cuantía correcta, con independencia de los demás efectos que procedan.",
    supuesto := fun s => !s.preavisoConcedido || (s.errorCalculoIndemnizacion && L.errorExcusable),
    conducta := fun s => s.indemnizacionOfrecida >= indemnizacionLegal s },
  -- NO FORMALIZADO: «En el resto de los supuestos, la decisión extintiva se considerará
  -- procedente cuando se acredite…» y «En otro caso se considerará improcedente» son
  -- calificaciones judiciales (definiciones), no reglas de conducta; y «la no concesión del
  -- preaviso o el error excusable … no determinará la improcedencia» es un efecto judicial
  -- negativo: sólo se formaliza la obligación correlativa 4.n11.
  -- a5
  { id := "5.n1", modalidad := .efecto,
    texto := "producirá iguales efectos que los indicados para el despido disciplinario",
    supuesto := fun s => s.declaracionJudicial, conducta := fun _ => true },
  { id := "5.n2", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tendrá derecho a la indemnización prevista en el apartado 1",
    supuesto := fun s => s.procedenciaDeclarada,
    conducta := fun s => s.indemnizacionOfrecida >= indemnizacionLegal s },
  { id := "5.n3", modalidad := .obligacion, destinatario := "el trabajador",
    texto := "el trabajador habrá de reintegrarle la indemnización percibida.",
    supuesto := fun s => s.improcedenciaDeclarada && s.readmision,
    conducta := fun s => s.reintegroIndemnizacion },
  { id := "5.n4", modalidad := .efecto,
    texto := "se deducirá de esta el importe de dicha indemnización.",
    supuesto := fun s => s.improcedenciaDeclarada && s.compensacionEconomica,
    conducta := fun _ => true }
  -- NO FORMALIZADO: «consolidándola de haberla recibido» y «se entenderá en situación de
  -- desempleo por causa a él no imputable» son efectos de la procedencia que remiten a los
  -- efectos del despido disciplinario (ref: ET art. 115); no son conducta autónoma.
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

/-- a1: falta de comunicación escrita: infracción en toda lectura. -/
example : veredictoConforme { comunicacionEscrita := false } = .contradictorio := by decide +kernel

/-- a1: indemnización inferior a la legal (2 años a 20 días/año = 40 000 ctms, se ofrecen
1 000): infracción. -/
example : veredictoConforme
    { aniosServicio := 2, salarioDiario := 1000, indemnizacionOfrecida := 1000 }
    = .contradictorio := by decide +kernel

/-- a1: indemnización exacta (1 año = 20 000 ctms): conforme. -/
example : veredictoConforme
    { aniosServicio := 1, salarioDiario := 1000, indemnizacionOfrecida := 20000 }
    = .robusto := by decide +kernel

/-- a1: causa económica sin poder pagar: la excepción 1.n3 sólo aplica si la situación
«es económica» (término abierto), y con ella queda exceptuada la obligación de indemnizar. -/
example : veredictoConforme
    { causaEconomica := true, noPuedePagar := true, constaEnComunicacion := true,
      copiaRepresentacionLegal := true, aniosServicio := 2, salarioDiario := 1000,
      indemnizacionOfrecida := 0 }
    = .interpretativo := by decide +kernel

/-- a2: sin licencia durante el preaviso: se infringe el derecho del trabajador. -/
example : veredictoConforme { enPeriodoPreaviso := true, licenciaConcedida := false }
    = .contradictorio := by decide +kernel

/-- a2: licencia de seis horas con retribución: conforme. -/
example : veredictoConforme
    { enPeriodoPreaviso := true, licenciaConcedida := true, retribucionMantenida := true }
    = .robusto := by decide +kernel

/-- a2: licencia sin mantenimiento de la retribución: se infringe el derecho. -/
example : veredictoConforme
    { enPeriodoPreaviso := true, retribucionMantenida := false }
    = .contradictorio := by decide +kernel

/-- a3: recurrir es un permiso; no genera infracción en ninguna lectura. -/
example : veredictoConforme { recurso := true } = .robusto := by decide +kernel

example : veredictoConforme { recurso := false } = .robusto := by decide +kernel

example : veredictoConforme { decisionExtintiva := false } = .robusto := by decide +kernel

/-- a4: móvil discriminatorio: la decisión extintiva es nula en toda lectura. -/
example : veredictoEfecto "4.n1" { movilDiscriminatorio := true } = .robusto := by decide +kernel

/-- a4: persona en periodo de suspensión: la nulidad cede si se declaran «motivos no
relacionados» y se acredita «suficientemente» (términos abiertos). -/
example : veredictoEfecto "4.n3" { suspensionProtegida := true } = .interpretativo := by decide +kernel

/-- a4: reintegración hace 6 meses (≤ 12): la nulidad depende de la lectura del «salvo». -/
example : veredictoEfecto "4.n8"
    { reintegradoReciente := true, mesesDesdeReintegracion := 6 }
    = .interpretativo := by decide +kernel

/-- a4: sin causa de nulidad ni infracción: conforme en toda lectura. -/
example : veredictoConforme { decisionExtintiva := true } = .robusto := by decide +kernel

/-- a5: la calificación judicial produce efectos. -/
example : veredictoEfecto "5.n1" { declaracionJudicial := true } = .robusto := by decide +kernel

/-- a5: procedencia sin abonar la indemnización (1 año = 20 000 ctms, se ofrecen 0): se
infringe el derecho del trabajador. -/
example : veredictoConforme
    { decisionExtintiva := false, procedenciaDeclarada := true, aniosServicio := 1,
      salarioDiario := 1000, indemnizacionOfrecida := 0 }
    = .contradictorio := by decide +kernel

/-- a5: improcedencia con readmisión y sin reintegro de la indemnización percibida: se
infringe la obligación del trabajador. -/
example : veredictoConforme
    { decisionExtintiva := false, improcedenciaDeclarada := true, readmision := true,
      reintegroIndemnizacion := false }
    = .contradictorio := by decide +kernel

/-- a5: sustitución de la readmisión por compensación económica: se deduce el importe. -/
example : veredictoEfecto "5.n4"
    { decisionExtintiva := false, improcedenciaDeclarada := true, compensacionEconomica := true }
    = .robusto := by decide +kernel

end ET.A53
