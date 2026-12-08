import LexBOE
/-!
# ET art. 16 — Contrato fijo-discontinuo

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Varias cláusulas («sin perjuicio…», criterios de objetividad/proporcionalidad/
  transparencia, «medidas que procedan», «peculiaridades que justifiquen», «sin solución
  de continuidad») no son reglas con supuesto/conducta decidibles o se toman como hechos;
  se omiten o se documentan (ver `NO FORMALIZADO` más abajo).
-/

namespace ET.A16
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de contrato fijo-discontinuo. -/
structure Caso where
  -- a1
  trabajoEstacional : Bool := false
  prestacionIntermitente : Bool := false
  periodosEjecucion : Bool := false
  contratasPrevisibles : Bool := false
  actividadOrdinaria : Bool := false
  esETT : Bool := false
  contratoFijoDiscontinuo : Bool := false
  -- a2
  formalizadoPorEscrito : Bool := true
  reflejaElementosEsenciales : Bool := true
  jornadaEstimada : Bool := false
  -- a3
  convenioEstableceCriterios : Bool := true
  hayLlamamiento : Bool := false
  llamamientoPorEscrito : Bool := true
  personaFijaDiscontinua : Bool := false
  empresaTrasladaCalendario : Bool := true
  hayIncumplimientoLlamamiento : Bool := false
  ejerceAcciones : Bool := false
  conoceIncumplimiento : Bool := false
  -- a4
  contratasComoCausa : Bool := false
  hayInactividad : Bool := false
  inactividadComoEspera : Bool := false
  plazoMaximoConv : Bool := false
  plazoInactividad : Nat := 0
  cumplidoPlazo : Bool := false
  medidasAdoptadas : Bool := true
  -- a5
  bolsaSectorial : Bool := false
  integraBolsa : Bool := false
  tiempoParcial : Bool := false
  censoAnual : Bool := false
  finActividad : Bool := false
  nuevoLlamamiento : Bool := false
  periodoMinimoLlamamiento : Bool := false
  cuantiaFinLlamamiento : Nat := 0
  -- a6
  ejercicioDerechoConciliacion : Bool := false
  otraCausa : Bool := false
  perjuicio : Bool := false
  antiguedadTodaDuracion : Bool := true
  -- a7
  periodoInactividad : Bool := false
  colectivoPrioritario : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición relevante. -/
structure Lectura where
  /-- a3 «con una antelación adecuada»: ¿la antelación del llamamiento es adecuada? -/
  antelacionAdecuada : Bool
  /-- a4 «Cuando la contratación fija-discontinua se justifique por la celebración de
  contratas…»: ¿la contratación se justifica por contratas? -/
  contrataJustificada : Bool
  /-- a6 «otras causas justificadas en base a derechos reconocidos en la ley o los
  convenios colectivos»: ¿concurre causa justificada? -/
  causaJustificada : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .obligacion, destinatario := "las partes",
    texto := "El contrato por tiempo indefinido fijo-discontinuo se concertará",
    supuesto := fun s => s.trabajoEstacional || (s.prestacionIntermitente && s.periodosEjecucion),
    conducta := fun s => s.contratoFijoDiscontinuo },
  { id := "1.n2", modalidad := .permiso, destinatario := "la empresa y la persona trabajadora",
    texto := "El contrato fijo-discontinuo podrá concertarse para el desarrollo de trabajos consistentes en la prestación de servicios en el marco de la ejecución de contratas",
    supuesto := fun s => s.contratasPrevisibles && s.actividadOrdinaria,
    conducta := fun s => s.contratoFijoDiscontinuo },
  -- ref: ET art. 10.3 Ley 14/1994 (empresas de trabajo temporal)
  { id := "1.n3", modalidad := .permiso, destinatario := "empresa de trabajo temporal",
    texto := "podrá celebrarse un contrato fijo-discontinuo entre una empresa de trabajo temporal",
    supuesto := fun s => s.esETT,
    conducta := fun s => s.contratoFijoDiscontinuo },
  -- a2 (ref: ET art. 8.2)
  { id := "2.n1", modalidad := .obligacion, destinatario := "las partes",
    texto := "se deberá formalizar necesariamente por escrito",
    supuesto := fun s => s.contratoFijoDiscontinuo,
    conducta := fun s => s.formalizadoPorEscrito },
  { id := "2.n2", modalidad := .obligacion, destinatario := "las partes",
    texto := "deberá reflejar los elementos esenciales de la actividad laboral",
    supuesto := fun s => s.contratoFijoDiscontinuo,
    conducta := fun s => s.reflejaElementosEsenciales },
  { id := "2.n3", modalidad := .permiso, destinatario := "las partes",
    texto := "podrán figurar con carácter estimado",
    supuesto := fun s => s.contratoFijoDiscontinuo,
    conducta := fun s => s.jornadaEstimada },
  -- a3
  { id := "3.n1", modalidad := .obligacion, destinatario := "convenio colectivo o acuerdo de empresa",
    texto := "se establecerán los criterios objetivos y formales por los que debe regirse el llamamiento",
    supuesto := fun _ => true,
    conducta := fun s => s.convenioEstableceCriterios },
  { id := "3.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "el llamamiento deberá realizarse por escrito o por otro medio que permita dejar constancia",
    supuesto := fun s => s.hayLlamamiento,
    conducta := fun s => s.llamamientoPorEscrito && L.antelacionAdecuada },
  { id := "3.n3", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa deberá trasladar a la representación legal de las personas trabajadoras",
    supuesto := fun s => s.personaFijaDiscontinua,
    conducta := fun s => s.empresaTrasladaCalendario },
  { id := "3.n4", modalidad := .permiso, destinatario := "las personas fijas-discontinuas",
    texto := "podrán ejercer las acciones que procedan",
    supuesto := fun s => s.hayIncumplimientoLlamamiento,
    conducta := fun s => s.ejerceAcciones },
  { id := "3.n5", modalidad := .definicion,
    texto := "iniciándose el plazo para ello desde el momento de la falta de este o desde el momento en que la conociesen",
    supuesto := fun s => s.hayIncumplimientoLlamamiento,
    conducta := fun s => s.conoceIncumplimiento },
  -- a4
  { id := "4.n1", modalidad := .prohibicion,
    texto := "los periodos de inactividad solo podrán producirse como plazos de espera de recolocación entre subcontrataciones",
    supuesto := fun s => s.contratasComoCausa && L.contrataJustificada && s.hayInactividad,
    conducta := fun s => !s.inactividadComoEspera },
  { id := "4.n2", modalidad := .permiso, destinatario := "convenios colectivos sectoriales",
    texto := "los convenios colectivos sectoriales podrán determinar un plazo máximo de inactividad entre subcontratas",
    supuesto := fun s => s.contratasComoCausa && L.contrataJustificada,
    conducta := fun s => s.plazoMaximoConv },
  -- «será de tres meses» (= 3 * mes) en defecto de previsión convencional.
  { id := "4.n3", modalidad := .efecto,
    texto := "en defecto de previsión convencional, será de tres meses",
    supuesto := fun s => s.contratasComoCausa && L.contrataJustificada && !s.plazoMaximoConv,
    conducta := fun _ => true },
  { id := "4.n4", modalidad := .obligacion, destinatario := "la empresa",
    texto := "la empresa adoptará las medidas coyunturales o definitivas que procedan",
    supuesto := fun s => s.cumplidoPlazo,
    conducta := fun s => s.medidasAdoptadas },
  -- a5
  { id := "5.n1", modalidad := .permiso, destinatario := "convenios colectivos de ámbito sectorial",
    texto := "podrán establecer una bolsa sectorial de empleo",
    supuesto := fun _ => true,
    conducta := fun s => s.bolsaSectorial },
  { id := "5.n2", modalidad := .permiso, destinatario := "las personas fijas-discontinuas",
    texto := "se podrán integrar las personas fijas-discontinuas durante los periodos de inactividad",
    supuesto := fun s => s.bolsaSectorial && s.periodoInactividad,
    conducta := fun s => s.integraBolsa },
  -- NO FORMALIZADO: 5.n3 «todo ello sin perjuicio de las obligaciones en materia de
  -- contratación y llamamiento efectivo…» es una cláusula de preservación, no una regla
  -- con supuesto/conducta decidibles.
  { id := "5.n4", modalidad := .permiso, destinatario := "convenios colectivos",
    texto := "la celebración a tiempo parcial de los contratos fijos-discontinuos",
    supuesto := fun _ => true,
    conducta := fun s => s.tiempoParcial },
  { id := "5.n5", modalidad := .permiso, destinatario := "convenios colectivos",
    texto := "la obligación de las empresas de elaborar un censo anual del personal fijo-discontinuo",
    supuesto := fun _ => true,
    conducta := fun s => s.censoAnual },
  { id := "5.n6", modalidad := .permiso, destinatario := "las empresas",
    texto := "podrán establecer un periodo mínimo de llamamiento anual y una cuantía por fin de llamamiento",
    supuesto := fun s => s.finActividad && !s.nuevoLlamamiento,
    conducta := fun s => s.periodoMinimoLlamamiento || s.cuantiaFinLlamamiento > 0 },
  -- a6
  { id := "6.n1", modalidad := .prohibicion, destinatario := "la empresa",
    texto := "no podrán sufrir perjuicios por el ejercicio de los derechos de conciliación",
    supuesto := fun s => s.ejercicioDerechoConciliacion || (s.otraCausa && L.causaJustificada),
    conducta := fun s => s.perjuicio },
  { id := "6.n2", modalidad := .derecho, destinatario := "las personas trabajadoras fijas-discontinuas",
    texto := "tienen derecho a que su antigüedad se calcule teniendo en cuenta toda la duración de la relación laboral",
    supuesto := fun s => s.personaFijaDiscontinua,
    conducta := fun s => s.antiguedadTodaDuracion },
  -- NO FORMALIZADO: 6.n3 «con la excepción de aquellas condiciones que exijan otro
  -- tratamiento en atención a su naturaleza y siempre que responda a criterios de
  -- objetividad, proporcionalidad y transparencia»: los criterios son abiertos y no se
  -- modelan como bit para acotar la enumeración.
  -- a7
  { id := "7.n1", modalidad := .derecho, destinatario := "las personas trabajadoras fijas-discontinuas",
    texto := "tendrán la consideración de colectivo prioritario para el acceso a las iniciativas de formación",
    supuesto := fun s => s.personaFijaDiscontinua && s.periodoInactividad,
    conducta := fun s => s.colectivoPrioritario }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- a1
/-- Trabajo estacional sin contrato fijo-discontinuo: 1.n1 se infringe en toda lectura. -/
example : veredictoConforme { trabajoEstacional := true } = .contradictorio := by decide +kernel

/-- Trabajo estacional con contrato fijo-discontinuo: conforme en toda lectura. -/
example : veredictoConforme { trabajoEstacional := true, contratoFijoDiscontinuo := true }
    = .robusto := by decide +kernel

/-- Prestación intermitente con periodos de ejecución y contrato fijo-discontinuo: conforme. -/
example : veredictoConforme
    { prestacionIntermitente := true, periodosEjecucion := true, contratoFijoDiscontinuo := true }
    = .robusto := by decide +kernel

-- a2
/-- Contrato fijo-discontinuo no formalizado por escrito: 2.n1 se infringe siempre. -/
example : veredictoConforme { contratoFijoDiscontinuo := true, formalizadoPorEscrito := false }
    = .contradictorio := by decide +kernel

/-- Contrato fijo-discontinuo que no refleja los elementos esenciales: 2.n2 se infringe. -/
example : veredictoConforme { contratoFijoDiscontinuo := true, reflejaElementosEsenciales := false }
    = .contradictorio := by decide +kernel

/-- Contrato fijo-discontinuo formalizado y con elementos esenciales: conforme. -/
example : veredictoConforme { contratoFijoDiscontinuo := true } = .robusto := by decide +kernel

-- a3
/-- Convenio que no establece criterios de llamamiento: 3.n1 se infringe siempre. -/
example : veredictoConforme { convenioEstableceCriterios := false } = .contradictorio := by decide +kernel

/-- Llamamiento por escrito pero con antelación «adecuada» o no según la lectura: 3.n2
depende de `L.antelacionAdecuada`. -/
example : veredictoConforme { hayLlamamiento := true } = .interpretativo := by decide +kernel

/-- Empresa que no traslada el calendario: 3.n3 se infringe siempre. -/
example : veredictoConforme { personaFijaDiscontinua := true, empresaTrasladaCalendario := false }
    = .contradictorio := by decide +kernel

-- a4
/-- Contratas como causa e inactividad que no es espera de recolocación: 4.n1 se infringe
sólo si la contratación «se justifica». -/
example : veredictoConforme { contratasComoCausa := true, hayInactividad := true }
    = .interpretativo := by decide +kernel

/-- En defecto de previsión convencional, el plazo máximo de tres meses opera como efecto
sólo si la contratación «se justifica». -/
example : veredictoEfecto "4.n3" { contratasComoCausa := true } = .interpretativo := by decide +kernel

/-- Inactividad como espera de recolocación: 4.n1 no se infringe, conforme. -/
example : veredictoConforme
    { contratasComoCausa := true, hayInactividad := true, inactividadComoEspera := true }
    = .robusto := by decide +kernel

-- a5
/-- Convenio que establece bolsa sectorial: meras permissions, conforme. -/
example : veredictoConforme { bolsaSectorial := true } = .robusto := by decide +kernel

/-- Convenio que acuerda tiempo parcial: permission, conforme. -/
example : veredictoConforme { tiempoParcial := true } = .robusto := by decide +kernel

/-- Periodo mínimo de llamamiento y cuantía por fin de llamamiento: permission, conforme. -/
example : veredictoConforme { finActividad := true, cuantiaFinLlamamiento := 1000 }
    = .robusto := by decide +kernel

-- a6
/-- Perjuicio por ejercicio de derechos de conciliación: 6.n1 se infringe siempre. -/
example : veredictoConforme { ejercicioDerechoConciliacion := true, perjuicio := true }
    = .contradictorio := by decide +kernel

/-- Perjuicio por una «causa justificada»: 6.n1 depende de `L.causaJustificada`. -/
example : veredictoConforme { otraCausa := true, perjuicio := true } = .interpretativo := by decide +kernel

/-- Antigüedad no calculada sobre toda la relación laboral: 6.n2 se infringe siempre. -/
example : veredictoConforme { personaFijaDiscontinua := true, antiguedadTodaDuracion := false }
    = .contradictorio := by decide +kernel

-- a7
/-- No considerado colectivo prioritario durante la inactividad: 7.n1 se infringe. -/
example : veredictoConforme
    { personaFijaDiscontinua := true, periodoInactividad := true, colectivoPrioritario := false }
    = .contradictorio := by decide +kernel

/-- Colectivo prioritario durante la inactividad: 7.n1 se cumple, conforme. -/
example : veredictoConforme { personaFijaDiscontinua := true, periodoInactividad := true }
    = .robusto := by decide +kernel

/-- Inactividad sin persona fija-discontinua: 7.n1 no aplica, conforme. -/
example : veredictoConforme { periodoInactividad := true } = .robusto := by decide +kernel

end ET.A16

