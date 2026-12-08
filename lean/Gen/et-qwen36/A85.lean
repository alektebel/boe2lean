import LexBOE
/-!
# ET art. 85 — Contenido de los convenios colectivos

Modelado:
* El artículo regula qué pueden/deben regular los convenios colectivos y los deberes de
  negociar que pesan sobre las partes. No hay duraciones ni cuantías que modelar.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las cláusulas «sin perjuicio de la libertad de las partes / de contratación» reservan la
  libertad de las partes y no excepcionan una norma concreta: no se modelan como
  `excepcionDe` (ver comentarios en cada norma).
-/

namespace ET.A85
open LexBOE

/-- Hechos de una situación sobre el contenido de un convenio colectivo. -/
structure Caso where
  -- 85.1
  respetoLeyes : Bool := true
  regulaMaterias : Bool := false
  hayLaudosArbitrales : Bool := false
  laudoTieneEficacia : Bool := false
  laudoImpugnable : Bool := false
  negociaIgualdad : Bool := true
  negociaPlanesIgualdad : Bool := true
  negociaProtocolos : Bool := true
  cubreFenomenosAdversos : Bool := true
  negociaMovilidad : Bool := true
  -- 85.2
  procedimientosDespidos : Bool := false
  empresasMasDe250 : Bool := false
  formalizaDeber : Bool := true
  ambitoEmpresarial : Bool := false
  formalizaEnMarco : Bool := true
  ambitoSuperior : Bool := false
  formalizaViaEmpresa : Bool := true
  aplicaReglas : Bool := true
  -- 85.3
  expresaPartes : Bool := true
  expresaAmbito : Bool := true
  expresaProcedimientos : Bool := true
  procedimientosEfectivos : Bool := true
  expresaDenuncia : Bool := true
  expresaComision : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- 85.1 «y, en general, cuantas otras afecten a las condiciones de empleo y al ámbito de
  relaciones»: ¿el convenio alcanza otras materias? -/
  alcanzaOtrasMaterias : Bool
  /-- 85.1 «o, en su caso, planes de igualdad»: ¿procede negociar planes de igualdad (en vez
  de meras medidas)? -/
  igualdadEnSuCaso : Bool
  /-- 85.1 «y otros fenómenos meteorológicos adversos»: ¿los protocolos cubren también estos
  fenómenos? -/
  fenomenosAdversos : Bool
  /-- 85.2 «en el ámbito correspondiente»: ¿el ámbito es el correspondiente? -/
  ambitoCorrespondiente : Bool
  /-- 85.2 b) «a través de las oportunas reglas de complementariedad»: ¿se aplican reglas de
  complementariedad? -/
  reglasComplementariedad : Bool
  /-- 85.3 c) «Procedimientos para solventar de manera efectiva las discrepancias»: ¿el
  procedimiento es efectivo? -/
  maneraEfectiva : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].flatMap fun e => [true, false].map fun f =>
        ⟨a, b, c, d, e, f⟩

def normas (L : Lectura) : Normas Caso := [
  -- 85.1, párrafo primero. «Dentro del respeto a las leyes» es condición del permiso.
  -- ref: ET arts. 40, 41, 47 y 51 (periodos de consulta)
  { id := "1.n1", modalidad := .permiso, destinatario := "los convenios colectivos",
    texto := "los convenios colectivos podrán regular materias de índole económica, laboral, sindical",
    supuesto := fun s => s.respetoLeyes, conducta := fun s => s.regulaMaterias },
  { id := "1.n2", modalidad := .efecto,
    texto := "los laudos arbitrales que a estos efectos puedan dictarse tendrán la misma eficacia y tramitación que los acuerdos en el periodo de consultas",
    supuesto := fun s => s.hayLaudosArbitrales, conducta := fun s => s.laudoTieneEficacia },
  { id := "1.n3", modalidad := .efecto,
    texto := "siendo susceptibles de impugnación en los mismos términos que los laudos dictados para la solución de las controversias derivadas de la aplicación de los convenios",
    supuesto := fun s => s.hayLaudosArbitrales, conducta := fun s => s.laudoImpugnable },
  -- «Sin perjuicio de la libertad de las partes…» reserva libertad; no excepciona esta norma.
  -- ref: Ley Orgánica 3/2007, cap. III, tít. IV
  { id := "1.n4", modalidad := .obligacion, destinatario := "las partes negociadoras",
    texto := "en la negociación de los mismos existirá, en todo caso, el deber de negociar medidas dirigidas a promover la igualdad de trato y de oportunidades entre mujeres y hombres en el ámbito laboral",
    supuesto := fun _ => true,
    conducta := fun s => s.negociaIgualdad && (!L.igualdadEnSuCaso || s.negociaPlanesIgualdad) },
  { id := "1.n5", modalidad := .obligacion, destinatario := "las partes negociadoras",
    texto := "se negociarán protocolos de actuación que recojan medidas de prevención de riesgos específicamente referidas a la actuación frente a catástrofes y otros fenómenos meteorológicos adversos",
    supuesto := fun _ => true,
    conducta := fun s => s.negociaProtocolos && (!L.fenomenosAdversos || s.cubreFenomenosAdversos) },
  -- ref: Ley 9/2025, de Movilidad Sostenible
  { id := "1.n6", modalidad := .obligacion, destinatario := "las partes negociadoras",
    texto := "existirá el deber de negociar medidas para promover la elaboración de planes de movilidad sostenible al trabajo",
    supuesto := fun _ => true, conducta := fun s => s.negociaMovilidad },
  -- 85.2
  { id := "2.n1", modalidad := .permiso,
    texto := "A través de la negociación colectiva se podrán articular procedimientos de información y seguimiento de los despidos objetivos",
    supuesto := fun _ => true, conducta := fun s => s.procedimientosDespidos },
  -- «sin perjuicio de la libertad de contratación que se reconoce a las partes» reserva
  -- libertad; no excepciona esta norma.
  { id := "2.n2", modalidad := .obligacion, destinatario := "las partes negociadoras",
    texto := "a través de la negociación colectiva se articulará el deber de negociar planes de igualdad en las empresas de más de doscientos cincuenta trabajadores",
    supuesto := fun s => s.empresasMasDe250, conducta := fun s => s.formalizaDeber },
  { id := "2.n3", modalidad := .obligacion,
    texto := "En los convenios colectivos de ámbito empresarial, el deber de negociar se formalizará en el marco de la negociación de dichos convenios",
    supuesto := fun s => s.ambitoEmpresarial, conducta := fun s => s.formalizaEnMarco },
  { id := "2.n4", modalidad := .obligacion,
    texto := "En los convenios colectivos de ámbito superior a la empresa, el deber de negociar se formalizará a través de la negociación colectiva que se desarrolle en la empresa",
    supuesto := fun s => s.ambitoSuperior,
    conducta := fun s => s.formalizaViaEmpresa && (!L.reglasComplementariedad || s.aplicaReglas) },
  -- 85.3. «Sin perjuicio de la libertad de contratación…» reserva libertad; no excepciona.
  { id := "3.n1", modalidad := .obligacion, destinatario := "los convenios colectivos",
    texto := "Determinación de las partes que los conciertan",
    supuesto := fun _ => true, conducta := fun s => s.expresaPartes },
  { id := "3.n2", modalidad := .obligacion, destinatario := "los convenios colectivos",
    texto := "Ámbito personal, funcional, territorial y temporal",
    supuesto := fun _ => true, conducta := fun s => s.expresaAmbito },
  -- ref: ET art. 82.3
  { id := "3.n3", modalidad := .obligacion, destinatario := "los convenios colectivos",
    texto := "Procedimientos para solventar de manera efectiva las discrepancias que puedan surgir",
    supuesto := fun _ => true,
    conducta := fun s => s.expresaProcedimientos && (!L.maneraEfectiva || s.procedimientosEfectivos) },
  { id := "3.n4", modalidad := .obligacion, destinatario := "los convenios colectivos",
    texto := "Forma y condiciones de denuncia del convenio, así como plazo mínimo para dicha denuncia antes de finalizar su vigencia",
    supuesto := fun _ => true, conducta := fun s => s.expresaDenuncia },
  -- ref: ET art. 83
  { id := "3.n5", modalidad := .obligacion, destinatario := "los convenios colectivos",
    texto := "Designación de una comisión paritaria de la representación de las partes negociadoras",
    supuesto := fun _ => true, conducta := fun s => s.expresaComision }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- No se negocian medidas de igualdad: el deber del 85.1 se infringe en toda lectura. -/
example : veredictoConforme { negociaIgualdad := false } = .contradictorio := by decide +kernel

/-- Laudos arbitrales: producen el efecto de tener la misma eficacia que los acuerdos. -/
example : veredictoEfecto "1.n2"
    { hayLaudosArbitrales := true, laudoTieneEficacia := true } = .robusto := by decide +kernel

/-- ¿Procede negociar planes de igualdad («en su caso»)? Depende de la lectura. -/
example : veredictoConforme
    { negociaIgualdad := true, negociaPlanesIgualdad := false } = .interpretativo := by decide +kernel

/-- Empresa de más de 250 trabajadores sin formalizar el deber: infracción en toda lectura. -/
example : veredictoConforme
    { empresasMasDe250 := true, formalizaDeber := false } = .contradictorio := by decide +kernel

/-- Ámbito superior sin aplicar «las oportunas reglas de complementariedad»: depende de la
lectura. -/
example : veredictoConforme
    { ambitoSuperior := true, aplicaReglas := false } = .interpretativo := by decide +kernel

/-- Convenio de ámbito empresarial que formaliza el deber en su marco: conforme. -/
example : veredictoConforme { ambitoEmpresarial := true } = .robusto := by decide +kernel

/-- Convenio que no expresa las partes: infracción en toda lectura. -/
example : veredictoConforme { expresaPartes := false } = .contradictorio := by decide +kernel

/-- Procedimientos no «efectivos»: depende de cómo se lea «de manera efectiva». -/
example : veredictoConforme { procedimientosEfectivos := false } = .interpretativo := by decide +kernel

/-- Convenio con todo el contenido mínimo: conforme en toda lectura. -/
example : veredictoConforme { } = .robusto := by decide +kernel

end ET.A85
