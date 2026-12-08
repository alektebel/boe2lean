import LexBOE
/-!
# ET art. 50 — Extinción por voluntad del trabajador

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las «causas justas» del apartado 1 se modelan como definiciones (no infringen);
  la consecuencia operativa está en el apartado 2 (derecho a indemnización).
-/

namespace ET.A50
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de extinción por voluntad del trabajador. -/
structure Caso where
  solicitaExtincion : Bool := false
  -- a)
  modificacion : Bool := false            -- modificación sin respetar lo previsto en el art. 41
  -- b)
  faltaPago : Bool := false
  retrasoDias : Nat := 0                  -- días de retraso sobre la fecha fijada para el abono
  mensualidadesAdeudadas : Nat := 0       -- mensualidades completas adeudadas en el período de un año
  retrasoMeses : Nat := 0                 -- meses con retraso en el pago (aún no consecutivos)
  -- c)
  incumplimiento : Bool := false
  fuerzaMayor : Bool := false
  negativaReintegrar : Bool := false
  supuestosArt40_41 : Bool := false
  sentenciaInjustificados : Bool := false
  -- 2)
  indemnizacionPagada : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a) «Las modificaciones sustanciales…»: ¿la modificación es sustancial? -/
  modificacionSustancial : Bool
  /-- a) «…que redunden en menoscabo de la dignidad del trabajador». -/
  menoscaboDignidad : Bool
  /-- b) «…o retrasos continuados en el abono del salario pactado»: ¿el retraso es continuado? -/
  retrasosContinuados : Bool
  /-- b) «Sin perjuicio de otros supuestos que por el juez… puedan considerarse causa justa». -/
  otrosSupuestosJustos : Bool
  /-- c) «Cualquier otro incumplimiento grave…»: ¿el incumplimiento es grave? -/
  incumplimientoGrave : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].map fun e => ⟨a, b, c, d, e⟩

/-- «se entenderá que hay retraso cuando se supere en quince días la fecha fijada». -/
def hayRetraso (s : Caso) : Bool := s.retrasoDias > 15

/-- ¿Concurre alguna causa justa? (apartado 1, letras a)–c) y la cláusula abierta). -/
def causaJusta (L : Lectura) (s : Caso) : Bool :=
  -- a)
  (s.modificacion && L.modificacionSustancial && L.menoscaboDignidad)
  -- b) falta de pago o retrasos continuados
  || s.faltaPago
  || (hayRetraso s && L.retrasosContinuados)
  -- b) otros supuestos que el juez pueda considerar causa justa
  || L.otrosSupuestosJustos
  -- b) tres mensualidades completas en un año
  || s.mensualidadesAdeudadas >= 3
  -- b) retraso durante seis meses
  || s.retrasoMeses >= 6
  -- c) incumplimiento grave, salvo fuerza mayor
  || (s.incumplimiento && L.incumplimientoGrave && !s.fuerzaMayor)
  -- c) negativa a reintegrar en supuestos de los arts. 40 y 41 con sentencia
  || (s.negativaReintegrar && s.supuestosArt40_41 && s.sentenciaInjustificados)

def normas (L : Lectura) : Normas Caso := [
  -- 1.1
  { id := "1.n1", modalidad := .definicion, destinatario := "el trabajador",
    texto := "Serán causas justas para que el trabajador pueda solicitar la extinción del contrato",
    supuesto := fun s => s.solicitaExtincion, conducta := fun s => causaJusta L s },
  -- 1.a
  -- ref: ET art. 41
  { id := "1.n2", modalidad := .definicion,
    texto := "Las modificaciones sustanciales en las condiciones de trabajo llevadas a cabo sin respetar lo previsto en el artículo 41 y que redunden en menoscabo de la dignidad del trabajador",
    supuesto := fun s => s.modificacion,
    conducta := fun s => L.modificacionSustancial && L.menoscaboDignidad },
  -- 1.b
  { id := "1.n3", modalidad := .definicion,
    texto := "La falta de pago o retrasos continuados en el abono del salario pactado",
    supuesto := fun s => s.faltaPago || (hayRetraso s && L.retrasosContinuados),
    conducta := fun _ => true },
  -- 1.b cláusula abierta (delegación al juez)
  { id := "1.n4", modalidad := .definicion, destinatario := "el juez, la jueza o el tribunal",
    texto := "Sin perjuicio de otros supuestos que por el juez, la jueza o el tribunal puedan considerarse causa justa a estos efectos",
    supuesto := fun _ => L.otrosSupuestosJustos, conducta := fun _ => true },
  -- 1.b definición legal de retraso
  { id := "1.n5", modalidad := .definicion,
    texto := "se entenderá que hay retraso cuando se supere en quince días la fecha fijada para el abono del salario",
    supuesto := fun s => s.retrasoDias > 15, conducta := fun _ => true },
  -- 1.b tres mensualidades
  { id := "1.n6", modalidad := .definicion,
    texto := "concurriendo la causa cuando se adeuden al trabajador o la trabajadora, en el período de un año, tres mensualidades completas de salario, aún no consecutivas",
    supuesto := fun s => s.mensualidadesAdeudadas >= 3, conducta := fun _ => true },
  -- 1.b seis meses
  { id := "1.n7", modalidad := .definicion,
    texto := "o cuando concurra retraso en el pago del salario durante seis meses, aún no consecutivos",
    supuesto := fun s => s.retrasoMeses >= 6, conducta := fun _ => true },
  -- 1.c
  { id := "1.n8", modalidad := .definicion,
    texto := "Cualquier otro incumplimiento grave de sus obligaciones por parte del empresario",
    supuesto := fun s => s.incumplimiento, conducta := fun s => L.incumplimientoGrave },
  -- 1.c excepción explícita
  { id := "1.n9", modalidad := .definicion, excepcionDe := ["1.n8"],
    texto := "salvo los supuestos de fuerza mayor",
    supuesto := fun s => s.fuerzaMayor, conducta := fun _ => true },
  -- 1.c negativa a reintegrar
  -- ref: ET arts. 40 y 41
  { id := "1.n10", modalidad := .definicion,
    texto := "así como la negativa del mismo a reintegrar al trabajador o la trabajadora en sus anteriores condiciones de trabajo en los supuestos previstos en los artículos 40 y 41, cuando una sentencia judicial haya declarado los mismos injustificados",
    supuesto := fun s => s.negativaReintegrar && s.supuestosArt40_41 && s.sentenciaInjustificados,
    conducta := fun _ => true },
  -- 2
  { id := "2.n1", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tendrá derecho a las indemnizaciones señaladas para el despido improcedente",
    supuesto := fun s => causaJusta L s, conducta := fun s => s.indemnizacionPagada }
]

/-! ## Casos de prueba -/

def veredictoCausaJusta (s : Caso) : Veredicto := veredicto fun L => causaJusta L s
def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Apartado 1: falta de pago → causa justa en toda lectura. -/
example : veredictoCausaJusta { faltaPago := true } = .robusto := by decide +kernel

/-- Apartado 1: modificación sin respetar el art. 41; «sustancial» y «menoscabo» son abiertos. -/
example : veredictoCausaJusta { modificacion := true } = .interpretativo := by decide +kernel

/-- Apartado 1: tres mensualidades adeudadas en el año → causa justa siempre. -/
example : veredictoCausaJusta { mensualidadesAdeudadas := 3 } = .robusto := by decide +kernel

/-- Apartado 1: incumplimiento; «grave» es abierto. -/
example : veredictoCausaJusta { incumplimiento := true } = .interpretativo := by decide +kernel

/-- Apartado 1: negativa a reintegrar con sentencia → causa justa en toda lectura. -/
example : veredictoCausaJusta
    { negativaReintegrar := true, supuestosArt40_41 := true, sentenciaInjustificados := true }
    = .robusto := by decide +kernel

/-- Apartado 2: causa justa (falta de pago) e indemnización impagada → infracción en toda lectura. -/
example : veredictoConforme { faltaPago := true, indemnizacionPagada := false } = .contradictorio := by decide +kernel

/-- Apartado 2: causa justa e indemnización pagada → conforme. -/
example : veredictoConforme { faltaPago := true, indemnizacionPagada := true } = .robusto := by decide +kernel

/-- Apartado 2: sin causa clara; depende de si el juez admite «otros supuestos». -/
example : veredictoConforme { indemnizacionPagada := false } = .interpretativo := by decide +kernel

/-- Apartado 2: indemnización pagada → conforme en toda lectura (aunque haya causa justa). -/
example : veredictoConforme { indemnizacionPagada := true } = .robusto := by decide +kernel

end ET.A50
