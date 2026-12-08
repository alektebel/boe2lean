import LexBOE
/-!
# ET art. 52 — Extinción del contrato por causas objetivas

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Dinero en céntimos.
* Cada término abierto o ambiguo es un `Bool` de `Lectura`; los veredictos cuantifican
  sobre ellos. Las referencias a otros artículos (ET 51.1) se comentan, no se formalizan.

-- NO FORMALIZADO: apartado d) «(Derogada)»: no contiene norma alguna.
-/

namespace ET.A52
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de extinción por causas objetivas. -/
structure Caso where
  -- a) ineptitud
  ineptitudConocidaOSobrevenida : Bool := false   -- conocida o sobrevenida tras la colocación efectiva
  ineptitudExistiaAntesPrueba : Bool := false
  periodoPruebaCumplido : Bool := false
  extinguePorIneptitud : Bool := false
  -- b) falta de adaptación
  hayModificacionTecnica : Bool := false
  faltaAdaptacion : Bool := false
  extinguePorFaltaAdaptacion : Bool := false
  cursoOfrecido : Bool := false
  formacionRealizada : Bool := false
  diasDesdeModificacion : Nat := 0
  diasDesdeFinFormacion : Nat := 0
  salarioMedio : Centimos := 0
  salarioAbonado : Centimos := 0
  -- c) causas del art. 51.1 con número inferior
  causaArt51 : Bool := false
  numeroAfectadoInferior : Bool := false
  extinguePorCausa51 : Bool := false
  prioridadRespetada : Bool := false
  -- e) entidades sin ánimo de lucro, insuficiencia de consignación
  contratoIndefinido : Bool := false
  entidadSinAnimolucro : Bool := false
  planesPublicosDeterminados : Bool := false
  sinDotacionEstable : Bool := false
  financiadosAdministraciones : Bool := false
  ingresosExternosFinalista : Bool := false
  insuficienciaConsignacion : Bool := false
  extinguePorConsignacion : Bool := false
  extincion : Bool := false                        -- se está extinguiendo el contrato
  numeroIgualOSuperior51 : Bool := false
  procedimientoSeguido : Bool := false
  deriving Repr

/-- Términos abiertos y ambigüedades: uno por aparición. -/
structure Lectura where
  /-- b) «cuando dichos cambios sean razonables»: ¿son razonables las modificaciones? -/
  cambiosRazonables : Bool
  /-- b) «hasta que hayan transcurrido, como mínimo, dos meses desde que se introdujo la
  modificación o desde que finalizó la formación»: ¿el plazo cuenta desde el fin de la
  formación (true) o desde la modificación (false)? -/
  cuentaDesdeFinFormacion : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

/-- Inicio del plazo de dos meses del apartado b), según la lectura. -/
def inicioPeriodo (s : Caso) (L : Lectura) : Nat :=
  if s.formacionRealizada && L.cuentaDesdeFinFormacion
    then s.diasDesdeFinFormacion
    else s.diasDesdeModificacion

def normas (L : Lectura) : Normas Caso := [
  -- a)
  { id := "a.n1", modalidad := .permiso,
    texto := "Por ineptitud del trabajador conocida o sobrevenida con posterioridad a su colocación efectiva en la empresa.",
    supuesto := fun s => s.ineptitudConocidaOSobrevenida,
    conducta := fun s => s.extinguePorIneptitud },
  { id := "a.n2", modalidad := .prohibicion,
    texto := "La ineptitud existente con anterioridad al cumplimiento de un periodo de prueba no podrá alegarse con posterioridad a dicho cumplimiento.",
    supuesto := fun s => s.ineptitudExistiaAntesPrueba && s.periodoPruebaCumplido,
    conducta := fun s => s.extinguePorIneptitud },
  -- b)
  { id := "b.n1", modalidad := .permiso,
    texto := "Por falta de adaptación del trabajador a las modificaciones técnicas operadas en su puesto de trabajo, cuando dichos cambios sean razonables.",
    supuesto := fun s => s.faltaAdaptacion && s.hayModificacionTecnica && L.cambiosRazonables,
    conducta := fun s => s.extinguePorFaltaAdaptacion },
  { id := "b.n2", modalidad := .obligacion, destinatario := "el empresario",
    texto := "Previamente el empresario deberá ofrecer al trabajador un curso dirigido a facilitar la adaptación a las modificaciones operadas.",
    supuesto := fun s => s.faltaAdaptacion && s.hayModificacionTecnica && L.cambiosRazonables,
    conducta := fun s => s.cursoOfrecido },
  { id := "b.n3", modalidad := .definicion,
    texto := "El tiempo destinado a la formación se considerará en todo caso tiempo de trabajo efectivo",
    supuesto := fun s => s.formacionRealizada, conducta := fun _ => true },
  { id := "b.n4", modalidad := .obligacion, destinatario := "el empresario",
    texto := "el empresario abonará al trabajador el salario medio que viniera percibiendo",
    supuesto := fun s => s.formacionRealizada,
    conducta := fun s => s.salarioAbonado >= s.salarioMedio },
  { id := "b.n5", modalidad := .prohibicion, destinatario := "el empresario",
    texto := "La extinción no podrá ser acordada por el empresario hasta que hayan transcurrido, como mínimo, dos meses desde que se introdujo la modificación o desde que finalizó la formación dirigida a la adaptación.",
    supuesto := fun s => s.faltaAdaptacion && s.hayModificacionTecnica && L.cambiosRazonables,
    conducta := fun s => s.extinguePorFaltaAdaptacion && inicioPeriodo s L < 2 * mes },
  -- c)
  -- ref: ET art. 51.1
  { id := "c.n1", modalidad := .permiso,
    texto := "Cuando concurra alguna de las causas previstas en el artículo 51.1 y la extinción afecte a un número inferior al establecido en el mismo.",
    supuesto := fun s => s.causaArt51 && s.numeroAfectadoInferior,
    conducta := fun s => s.extinguePorCausa51 },
  { id := "c.n2", modalidad := .derecho, destinatario := "Los representantes de los trabajadores",
    texto := "Los representantes de los trabajadores tendrán prioridad de permanencia en la empresa en el supuesto al que se refiere este apartado.",
    supuesto := fun s => s.causaArt51 && s.numeroAfectadoInferior,
    conducta := fun s => s.prioridadRespetada },
  -- e)
  { id := "e.n1", modalidad := .permiso,
    texto := "En el caso de contratos por tiempo indefinido concertados directamente por entidades sin ánimo de lucro para la ejecución de planes y programas públicos determinados, sin dotación económica estable y financiados por las Administraciones Públicas mediante consignaciones presupuestarias o extrapresupuestarias anuales consecuencia de ingresos externos de carácter finalista, por la insuficiencia de la correspondiente consignación para el mantenimiento del contrato de trabajo de que se trate.",
    supuesto := fun s => s.contratoIndefinido && s.entidadSinAnimolucro &&
      s.planesPublicosDeterminados && s.sinDotacionEstable &&
      s.financiadosAdministraciones && s.ingresosExternosFinalista &&
      s.insuficienciaConsignacion,
    conducta := fun s => s.extinguePorConsignacion },
  -- ref: ET art. 51.1
  { id := "e.n2", modalidad := .obligacion,
    texto := "se deberá seguir el procedimiento previsto en dicho artículo",
    supuesto := fun s => s.extincion && s.numeroIgualOSuperior51,
    conducta := fun s => s.procedimientoSeguido }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- a) Ineptitud sobrevenida, sin prueba de por medio: extinción permitida en toda lectura. -/
example : veredictoConforme
    { ineptitudConocidaOSobrevenida := true, extinguePorIneptitud := true }
    = .robusto := by decide +kernel

/-- a) Ineptitud anterior a un periodo de prueba ya cumplido: no puede alegarse (infracción). -/
example : veredictoConforme
    { ineptitudExistiaAntesPrueba := true, periodoPruebaCumplido := true,
      extinguePorIneptitud := true }
    = .contradictorio := by decide +kernel

/-- a) Ineptitud anterior pero sin periodo de prueba cumplido: la prohibición no aplica. -/
example : veredictoConforme
    { ineptitudExistiaAntesPrueba := true, periodoPruebaCumplido := false,
      ineptitudConocidaOSobrevenida := true, extinguePorIneptitud := true }
    = .robusto := by decide +kernel

/-- b) Falta de adaptación con curso ofrecido y dos meses transcurridos: conforme. -/
example : veredictoConforme
    { faltaAdaptacion := true, hayModificacionTecnica := true,
      extinguePorFaltaAdaptacion := true, cursoOfrecido := true,
      diasDesdeModificacion := 2 * mes }
    = .robusto := by decide +kernel

/-- b) Formación realizada sin abonar el salario medio: infracción en toda lectura. -/
example : veredictoConforme
    { formacionRealizada := true, salarioMedio := 1000, salarioAbonado := 0 }
    = .contradictorio := by decide +kernel

/-- b) Extinción antes de dos meses: sólo infringe si los cambios son «razonables». -/
example : veredictoConforme
    { faltaAdaptacion := true, hayModificacionTecnica := true,
      extinguePorFaltaAdaptacion := true, cursoOfrecido := true,
      diasDesdeModificacion := 30 }
    = .interpretativo := by decide +kernel

/-- b) Plazo de dos meses con formación: ¿cuenta desde el fin de la formación o desde la
modificación? Depende de la lectura. -/
example : veredictoConforme
    { faltaAdaptacion := true, hayModificacionTecnica := true,
      extinguePorFaltaAdaptacion := true, cursoOfrecido := true,
      formacionRealizada := true, diasDesdeModificacion := 60,
      diasDesdeFinFormacion := 30 }
    = .interpretativo := by decide +kernel

/-- c) Causa del 51.1 con número inferior y prioridad respetada: conforme. -/
example : veredictoConforme
    { causaArt51 := true, numeroAfectadoInferior := true,
      extinguePorCausa51 := true, prioridadRespetada := true }
    = .robusto := by decide +kernel

/-- c) No se respeta la prioridad de permanencia: infracción del derecho. -/
example : veredictoConforme
    { causaArt51 := true, numeroAfectadoInferior := true, prioridadRespetada := false }
    = .contradictorio := by decide +kernel

/-- c) Sin causa del art. 51.1: ninguna norma del apartado aplica. -/
example : veredictoConforme { causaArt51 := false } = .robusto := by decide +kernel

/-- e) Insuficiencia de consignación con número inferior: extinción permitida. -/
example : veredictoConforme
    { contratoIndefinido := true, entidadSinAnimolucro := true,
      planesPublicosDeterminados := true, sinDotacionEstable := true,
      financiadosAdministraciones := true, ingresosExternosFinalista := true,
      insuficienciaConsignacion := true, extinguePorConsignacion := true }
    = .robusto := by decide +kernel

/-- e) Extinción con número igual o superior al del 51.1 sin seguir el procedimiento:
infracción. -/
example : veredictoConforme
    { contratoIndefinido := true, entidadSinAnimolucro := true,
      planesPublicosDeterminados := true, sinDotacionEstable := true,
      financiadosAdministraciones := true, ingresosExternosFinalista := true,
      insuficienciaConsignacion := true, extinguePorConsignacion := true,
      extincion := true, numeroIgualOSuperior51 := true,
      procedimientoSeguido := false }
    = .contradictorio := by decide +kernel

/-- e) Contrato no indefinido: el apartado e) no aplica. -/
example : veredictoConforme { contratoIndefinido := false } = .robusto := by decide +kernel

end ET.A52
