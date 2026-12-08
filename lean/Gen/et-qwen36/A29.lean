import LexBOE
/-!
# ET art. 29 — Liquidación y pago

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Dinero en céntimos.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A29
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de liquidación y pago. -/
structure Caso where
  -- a29.1
  haySalario : Bool := true
  pagoPuntualYDocumental : Bool := true
  fechaConvenida : Bool := true
  pagoSegunUsos : Bool := false
  retribucionPeriodica : Bool := true
  periodoRetribucion : Nat := 30            -- días
  anticipoSolicitado : Bool := false
  trabajoRealizado : Bool := true
  diaPagoLlegado : Bool := false
  anticipoPagado : Bool := false
  reciboEntregado : Bool := true
  reciboModeloOficial : Bool := true
  convenioOAcuerdoOtroModelo : Bool := false
  otroModeloEstablecido : Bool := false
  fijosDiscontinuos : Bool := false
  conclusionPeriodoActividad : Bool := false
  liquidacionSujetaTramites : Bool := true
  -- a29.2
  salarioComision : Bool := false
  negocioRealizadoYPagado : Bool := false
  pactoOtraCosa : Bool := false
  liquidacionAnual : Bool := true
  peticionComunicaciones : Bool := false
  comunicacionesFacilitadas : Bool := false
  -- a29.3
  moraEnPago : Bool := false
  adeudado : Nat := 0                       -- céntimos
  interesPagado : Nat := 0                  -- céntimos
  -- a29.4
  hayPagoSalario : Bool := true
  informeComite : Bool := false
  pagoEnMonedaLegal : Bool := true
  pagoMedianteCheque : Bool := false
  pagoEnOtraModalidad : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a29.1 n1 «o conforme a los usos y costumbres»: ¿rigen los usos y costumbres como
  estándar alternativo de fecha y lugar (true) o sólo vale lo convenido (false)? -/
  usosYCostumbres : Bool
  /-- a29.1 n6 «que contenga con la debida claridad y separación las diferentes percepciones
  del trabajador, así como las deducciones que legalmente procedan»: ¿el otro modelo las
  contiene con la debida claridad y separación? -/
  claridadYSeparacion : Bool
  /-- a29.4 n1 «u otra modalidad de pago similar»: ¿la modalidad de pago empleada es
  «similar» a las permitidas (cheque u otra a través de entidades de crédito)? -/
  modalidadSimilar : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a29.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "La liquidación y el pago del salario se harán puntual y documentalmente en la fecha y lugar convenidos o conforme a los usos y costumbres",
    supuesto := fun s => s.haySalario,
    conducta := fun s => s.pagoPuntualYDocumental &&
      (s.fechaConvenida || s.pagoSegunUsos || L.usosYCostumbres) },
  { id := "1.n2", modalidad := .prohibicion,
    texto := "El periodo de tiempo a que se refiere el abono de las retribuciones periódicas y regulares no podrá exceder de un mes",
    supuesto := fun s => s.retribucionPeriodica,
    conducta := fun s => s.periodoRetribucion > mes },
  { id := "1.n3", modalidad := .derecho,
    destinatario := "El trabajador y, con su autorización, sus representantes legales",
    texto := "tendrán derecho a percibir, sin que llegue el día señalado para el pago, anticipos a cuenta del trabajo ya realizado",
    supuesto := fun s => s.anticipoSolicitado && s.trabajoRealizado && !s.diaPagoLlegado,
    conducta := fun s => s.anticipoPagado },
  { id := "1.n4", modalidad := .obligacion,
    texto := "La documentación del salario se realizará mediante la entrega al trabajador de un recibo individual y justificativo del pago del mismo",
    supuesto := fun s => s.haySalario,
    conducta := fun s => s.reciboEntregado },
  { id := "1.n5", modalidad := .obligacion,
    texto := "El recibo de salarios se ajustará al modelo que apruebe el Ministerio de Empleo y Seguridad Social",
    supuesto := fun s => s.reciboEntregado,
    conducta := fun s => s.reciboModeloOficial },
  -- ref: convenio colectivo
  { id := "1.n6", modalidad := .permiso, excepcionDe := ["1.n5"],
    texto := "salvo que por convenio colectivo o, en su defecto, por acuerdo entre la empresa y los representantes de los trabajadores, se establezca otro modelo que contenga con la debida claridad y separación las diferentes percepciones del trabajador, así como las deducciones que legalmente procedan",
    supuesto := fun s => s.convenioOAcuerdoOtroModelo && s.otroModeloEstablecido && L.claridadYSeparacion,
    conducta := fun s => s.otroModeloEstablecido },
  -- ref: ET art. 49.2
  { id := "1.n7", modalidad := .obligacion,
    texto := "se llevará a cabo con sujeción a los trámites y garantías establecidos en el artículo 49.2",
    supuesto := fun s => s.fijosDiscontinuos && s.conclusionPeriodoActividad,
    conducta := fun s => s.liquidacionSujetaTramites },
  -- a29.2
  { id := "2.n1", modalidad := .efecto,
    texto := "El derecho al salario a comisión nacerá en el momento de realizarse y pagarse el negocio, la colocación o venta en que hubiera intervenido el trabajador",
    supuesto := fun s => s.salarioComision && s.negocioRealizadoYPagado,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .obligacion,
    texto := "liquidándose y pagándose, salvo que se hubiese pactado otra cosa, al finalizar el año",
    supuesto := fun s => s.salarioComision,
    conducta := fun s => s.liquidacionAnual },
  { id := "2.n3", modalidad := .permiso, excepcionDe := ["2.n2"],
    texto := "salvo que se hubiese pactado otra cosa",
    supuesto := fun s => s.pactoOtraCosa,
    conducta := fun _ => true },
  { id := "2.n4", modalidad := .permiso, destinatario := "El trabajador y sus representantes legales",
    texto := "pueden pedir en cualquier momento comunicaciones de la parte de los libros referentes a tales devengos",
    supuesto := fun s => s.peticionComunicaciones,
    conducta := fun s => s.comunicacionesFacilitadas },
  -- a29.3
  { id := "3.n1", modalidad := .definicion,
    texto := "El interés por mora en el pago del salario será el diez por ciento de lo adeudado",
    supuesto := fun s => s.moraEnPago,
    conducta := fun s => s.interesPagado == proporcional s.adeudado 10 100 },
  -- a29.4
  -- ref: pago delegado de las prestaciones de la Seguridad Social (LGSS)
  { id := "4.n1", modalidad := .permiso, destinatario := "el empresario",
    texto := "podrá efectuarlo el empresario en moneda de curso legal o mediante cheque u otra modalidad de pago similar a través de entidades de crédito, previo informe al comité de empresa o delegados de personal",
    supuesto := fun s => s.hayPagoSalario && s.informeComite &&
      (s.pagoEnMonedaLegal || s.pagoMedianteCheque ||
        (s.pagoEnOtraModalidad && L.modalidadSimilar)),
    conducta := fun s => s.pagoEnMonedaLegal || s.pagoMedianteCheque ||
      (s.pagoEnOtraModalidad && L.modalidadSimilar) }
]

/-! ## Consultas de veredicto -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

def conductaDe (ns : Normas Caso) (id : String) (s : Caso) : Bool :=
  match ns.find? (fun n => n.id == id) with
  | some n => n.conducta s
  | none => false

def aplicaDe (ns : Normas Caso) (id : String) (s : Caso) : Bool :=
  match ns.find? (fun n => n.id == id) with
  | some n => aplica ns n s
  | none => false

def veredictoInteres (s : Caso) : Veredicto :=
  veredicto fun L => conductaDe (normas L) "3.n1" s

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => aplicaDe (normas L) id s

/-! ## Casos de prueba -/

/-- a29.1: periodo de abono de dos meses: excede el límite de un mes; infracción en toda
lectura. -/
example : veredictoConforme { retribucionPeriodica := true, periodoRetribucion := 60 }
  = .contradictorio := by decide +kernel

/-- a29.1: sin fecha convenida y sin pago según usos: la conformidad depende de si «los usos
y costumbres» son un estándar alternativo válido. -/
example : veredictoConforme
    { fechaConvenida := false, pagoSegunUsos := false, pagoPuntualYDocumental := true }
    = .interpretativo := by decide +kernel

/-- a29.1: recibo no conforme al modelo oficial, pero hay convenio con otro modelo: la
excepción depende de si el otro modelo tiene «la debida claridad y separación». -/
example : veredictoConforme
    { reciboEntregado := true, reciboModeloOficial := false,
      convenioOAcuerdoOtroModelo := true, otroModeloEstablecido := true }
    = .interpretativo := by decide +kernel

/-- a29.1: anticipo solicitado antes del día del pago, por trabajo ya realizado, y no
pagado: el derecho del trabajador se infringe en toda lectura. -/
example : veredictoConforme
    { anticipoSolicitado := true, trabajoRealizado := true, diaPagoLlegado := false,
      anticipoPagado := false }
    = .contradictorio := by decide +kernel

/-- a29.1: fijos-discontinuos, conclusión de periodo de actividad sin sujeción a los
trámites del art. 49.2: infracción. -/
example : veredictoConforme
    { fijosDiscontinuos := true, conclusionPeriodoActividad := true,
      liquidacionSujetaTramites := false }
    = .contradictorio := by decide +kernel

/-- a29.2: el derecho al salario a comisión nace al realizarse y pagarse el negocio. -/
example : veredictoEfecto "2.n1"
    { salarioComision := true, negocioRealizadoYPagado := true }
    = .robusto := by decide +kernel

/-- a29.2: comisión no liquidada al finalizar el año y sin pacto en contra: infracción. -/
example : veredictoConforme
    { salarioComision := true, liquidacionAnual := false, pactoOtraCosa := false }
    = .contradictorio := by decide +kernel

/-- a29.2: con pacto de otra cosa, la liquidación anual queda exceptuada: conforme. -/
example : veredictoConforme
    { salarioComision := true, liquidacionAnual := false, pactoOtraCosa := true }
    = .robusto := by decide +kernel

/-- a29.3: interés correcto (10 % de 10000 = 1000 céntimos) en toda lectura. -/
example : veredictoInteres { moraEnPago := true, adeudado := 10000, interesPagado := 1000 }
  = .robusto := by decide +kernel

/-- a29.3: interés distinto del diez por ciento: la conducta definitoria falla en toda
lectura. -/
example : veredictoInteres { moraEnPago := true, adeudado := 10000, interesPagado := 500 }
  = .contradictorio := by decide +kernel

/-- a29.3: una `definicion` nunca infringe, aunque el interés pagado sea erróneo. -/
example : veredictoConforme { moraEnPago := true, adeudado := 10000, interesPagado := 0 }
  = .robusto := by decide +kernel

/-- a29.4: pago en moneda de curso legal con informe al comité: el permiso aplica en toda
lectura. -/
example : veredictoAplica "4.n1" { informeComite := true, pagoEnMonedaLegal := true }
  = .robusto := by decide +kernel

/-- a29.4: otra modalidad de pago: el permiso aplica sólo si es «similar». -/
example : veredictoAplica "4.n1"
    { informeComite := true, pagoEnMonedaLegal := false, pagoMedianteCheque := false,
      pagoEnOtraModalidad := true }
    = .interpretativo := by decide +kernel

/-- a29.4: sin informe previo al comité, el permiso no llega a aplicar. -/
example : veredictoAplica "4.n1" { informeComite := false, pagoEnMonedaLegal := true }
  = .contradictorio := by decide +kernel

end ET.A29
