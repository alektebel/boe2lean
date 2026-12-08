import LexBOE
/-!
# ET art. 89 — Tramitación

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las referencias a los arts. 83 y 84 no se formalizan (son lex specialis externa).
-/

namespace ET.A89
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de tramitación de negociación colectiva. -/
structure Caso where
  promueveNegociacion : Bool := true
  comunicacionEnviada : Bool := false
  comunicacionDetallada : Bool := false
  comunicacionPorEscrito : Bool := false
  promocionPorDenunciaVigente : Bool := false
  comunicacionSimultanea : Bool := false
  copiaAutoridadLaboral : Bool := false
  seNiegaAIniciar : Bool := false
  revisarConvenioVencido : Bool := false
  recepcionComunicacion : Bool := false
  contestaPorEscrito : Bool := false
  hayNegociacion : Bool := false
  negociaDeBuenaFe : Bool := false
  hayViolencia : Bool := false
  ambasPartesComprueban : Bool := false
  diasParaConstitucion : Nat := 0
  respondePropuesta : Bool := false
  estableceCalendario : Bool := false
  hayAcuerdo : Bool := false
  acuerdoConMayoria : Bool := false
  hayDeliberaciones : Bool := false
  intervencionMediador : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.6 «por causa legal o convencionalmente establecida»: ¿la causa de la negativa es
  legal o convencionalmente establecida? -/
  causaLegalOConvencional : Bool
  /-- a1.7 «se deberá contestar por escrito y motivadamente»: ¿la respuesta es motivada? -/
  respuestaMotivada : Bool
  /-- a1.8 «negociar bajo el principio de la buena fe»: ¿se negocia de buena fe? -/
  negociacionBuenaFe : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .obligacion,
    destinatario := "La representación de los trabajadores, o de los empresarios",
    texto := "lo comunicará a la otra parte",
    supuesto := fun s => s.promueveNegociacion,
    conducta := fun s => s.comunicacionEnviada },
  { id := "1.n2", modalidad := .obligacion,
    destinatario := "La representación de los trabajadores, o de los empresarios",
    texto := "expresando detalladamente en la comunicación, que deberá hacerse por escrito, la legitimación que ostenta de conformidad con los artículos anteriores, los ámbitos del convenio y las materias objeto de negociación",
    supuesto := fun s => s.promueveNegociacion,
    conducta := fun s => s.comunicacionDetallada },
  { id := "1.n3", modalidad := .obligacion,
    destinatario := "La representación de los trabajadores, o de los empresarios",
    texto := "que deberá hacerse por escrito",
    supuesto := fun s => s.promueveNegociacion,
    conducta := fun s => s.comunicacionPorEscrito },
  { id := "1.n4", modalidad := .obligacion,
    texto := "la comunicación deberá efectuarse simultáneamente con el acto de la denuncia",
    supuesto := fun s => s.promocionPorDenunciaVigente,
    conducta := fun s => s.comunicacionSimultanea },
  { id := "1.n5", modalidad := .obligacion,
    texto := "se enviará copia, a efectos de registro, a la autoridad laboral correspondiente en función del ámbito territorial del convenio",
    supuesto := fun s => s.comunicacionEnviada,
    conducta := fun s => s.copiaAutoridadLaboral },
  -- ref: ET arts. 83 y 84 (sin perjuicio de lo establecido en los artículos 83 y 84)
  { id := "1.n6", modalidad := .prohibicion,
    destinatario := "La parte receptora de la comunicación",
    texto := "solo podrá negarse a la iniciación de las negociaciones por causa legal o convencionalmente establecida, o cuando no se trate de revisar un convenio ya vencido",
    supuesto := fun s => s.seNiegaAIniciar && !L.causaLegalOConvencional && s.revisarConvenioVencido,
    conducta := fun s => s.seNiegaAIniciar },
  { id := "1.n7", modalidad := .obligacion,
    destinatario := "La parte receptora de la comunicación",
    texto := "se deberá contestar por escrito y motivadamente",
    supuesto := fun s => s.recepcionComunicacion,
    conducta := fun s => s.contestaPorEscrito && L.respuestaMotivada },
  { id := "1.n8", modalidad := .obligacion, destinatario := "Ambas partes",
    texto := "estarán obligadas a negociar bajo el principio de la buena fe",
    supuesto := fun s => s.hayNegociacion,
    conducta := fun s => s.negociaDeBuenaFe && L.negociacionBuenaFe },
  { id := "1.n9", modalidad := .efecto,
    texto := "quedará suspendida de inmediato la negociación en curso hasta la desaparición de aquella",
    supuesto := fun s => s.hayViolencia && s.ambasPartesComprueban,
    conducta := fun _ => true },
  { id := "2.n1", modalidad := .obligacion,
    texto := "se procederá a constituir la comisión negociadora",
    supuesto := fun s => s.recepcionComunicacion,
    conducta := fun s => s.diasParaConstitucion <= mes },
  { id := "2.n2", modalidad := .obligacion,
    destinatario := "la parte receptora de la comunicación",
    texto := "la parte receptora de la comunicación deberá responder a la propuesta de negociación",
    supuesto := fun s => s.recepcionComunicacion,
    conducta := fun s => s.respondePropuesta },
  { id := "2.n3", modalidad := .obligacion, destinatario := "ambas partes",
    texto := "ambas partes establecerán un calendario o plan de negociación",
    supuesto := fun s => s.recepcionComunicacion,
    conducta := fun s => s.estableceCalendario },
  { id := "3.n1", modalidad := .obligacion,
    texto := "el voto favorable de la mayoría de cada una de las dos representaciones",
    supuesto := fun s => s.hayAcuerdo,
    conducta := fun s => s.acuerdoConMayoria },
  { id := "4.n1", modalidad := .permiso, destinatario := "las partes",
    texto := "las partes podrán acordar la intervención de un mediador designado por ellas",
    supuesto := fun s => s.hayDeliberaciones,
    conducta := fun s => s.intervencionMediador }
]

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun L => conforme (normas L) s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- Apartado 1
/-- Comunicación completa y copia a la autoridad laboral: conforme en toda lectura. -/
example : veredictoConforme
    { comunicacionEnviada := true, comunicacionDetallada := true,
      comunicacionPorEscrito := true, copiaAutoridadLaboral := true }
    = .robusto := by decide +kernel

/-- Sin comunicación: se infringen 1.n1, 1.n2 y 1.n3 en toda lectura. -/
example : veredictoConforme { } = .contradictorio := by decide +kernel

/-- Negativa a iniciar revisando un convenio vencido: depende de si hay causa legal/convencional. -/
example : veredictoConforme
    { comunicacionEnviada := true, comunicacionDetallada := true,
      comunicacionPorEscrito := true, copiaAutoridadLaboral := true,
      seNiegaAIniciar := true, revisarConvenioVencido := true }
    = .interpretativo := by decide +kernel

-- Apartado 2
/-- Sin recepción de comunicación: las reglas del apartado 2 no aplican; conforme. -/
example : veredictoConforme
    { comunicacionEnviada := true, comunicacionDetallada := true,
      comunicacionPorEscrito := true, copiaAutoridadLaboral := true }
    = .robusto := by decide +kernel

/-- Comisión no constituida en plazo y sin respuesta ni calendario: infracción en toda lectura. -/
example : veredictoConforme
    { recepcionComunicacion := true, diasParaConstitucion := 31,
      respondePropuesta := false, estableceCalendario := false,
      contestaPorEscrito := false, comunicacionEnviada := true,
      comunicacionDetallada := true, comunicacionPorEscrito := true,
      copiaAutoridadLaboral := true }
    = .contradictorio := by decide +kernel

/-- Plazo cumplido y propuesta contestada, pero la respuesta motivada depende de la lectura. -/
example : veredictoConforme
    { recepcionComunicacion := true, diasParaConstitucion := 30,
      respondePropuesta := true, estableceCalendario := true,
      contestaPorEscrito := true, comunicacionEnviada := true,
      comunicacionDetallada := true, comunicacionPorEscrito := true,
      copiaAutoridadLaboral := true }
    = .interpretativo := by decide +kernel

-- Apartado 3
/-- Acuerdo con voto favorable de la mayoría: conforme en toda lectura. -/
example : veredictoConforme
    { hayAcuerdo := true, acuerdoConMayoria := true, comunicacionEnviada := true,
      comunicacionDetallada := true, comunicacionPorEscrito := true,
      copiaAutoridadLaboral := true }
    = .robusto := by decide +kernel

/-- Acuerdo sin mayoría: se infringe 3.n1 en toda lectura. -/
example : veredictoConforme
    { hayAcuerdo := true, acuerdoConMayoria := false, comunicacionEnviada := true,
      comunicacionDetallada := true, comunicacionPorEscrito := true,
      copiaAutoridadLaboral := true }
    = .contradictorio := by decide +kernel

/-- Sin acuerdo de comisión: 3.n1 no aplicable; conforme. -/
example : veredictoConforme
    { hayAcuerdo := false, comunicacionEnviada := true, comunicacionDetallada := true,
      comunicacionPorEscrito := true, copiaAutoridadLaboral := true }
    = .robusto := by decide +kernel

-- Apartado 4
/-- Mediador acordado: el permiso no infringe; conforme. -/
example : veredictoConforme
    { hayDeliberaciones := true, intervencionMediador := true,
      comunicacionEnviada := true, comunicacionDetallada := true,
      comunicacionPorEscrito := true, copiaAutoridadLaboral := true }
    = .robusto := by decide +kernel

/-- Sin mediador: el permiso tampoco infringe; conforme. -/
example : veredictoConforme
    { hayDeliberaciones := true, intervencionMediador := false,
      comunicacionEnviada := true, comunicacionDetallada := true,
      comunicacionPorEscrito := true, copiaAutoridadLaboral := true }
    = .robusto := by decide +kernel

/-- Sin deliberaciones: el permiso no aplicable; conforme. -/
example : veredictoConforme
    { hayDeliberaciones := false, intervencionMediador := true,
      comunicacionEnviada := true, comunicacionDetallada := true,
      comunicacionPorEscrito := true, copiaAutoridadLaboral := true }
    = .robusto := by decide +kernel

-- Efecto (1.n9): violencia comprobada por ambas partes produce suspensión automática.
example : veredictoEfecto "1.n9"
    { hayViolencia := true, ambasPartesComprueban := true }
    = .robusto := by decide +kernel

end ET.A89
