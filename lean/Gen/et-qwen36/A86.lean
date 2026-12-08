import LexBOE
/-!
# ET art. 86 — Vigencia

Modelado:
* Duraciones en días; «año» = 365 días (aproximación del formalizador: el ET cuenta años
  de calendario).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A86
open LexBOE

def anio : Nat := 365

/-- Hechos de una situación de vigencia de convenio colectivo. -/
structure Caso where
  -- a1
  pactoDuracion : Bool := true
  distintosPeriodos : Bool := false
  vigenciaConvenio : Bool := true
  legitimados : Bool := false
  negociaRevision : Bool := false
  -- a2
  pactoEnContrario : Bool := false
  denunciaExpresa : Bool := false
  prorrogado : Bool := false
  -- a3
  denunciado : Bool := false
  concluidaDuracion : Bool := false
  vigenciaSegunConvenio : Bool := false
  negociandoRenovacion : Bool := false
  pactoRenovacion : Bool := false
  vigenciaMantenida : Bool := false
  renunciaHuelga : Bool := false
  decaeRenuncia : Bool := false
  acuerdoParcial : Bool := false
  vigenciaAcuerdo : Bool := false
  -- a4
  diasDesdeDenuncia : Nat := 0
  nuevoConvenio : Bool := false
  mediacion : Bool := false
  pactoArbitraje : Bool := false
  arbitraje : Bool := false
  laudo : Bool := false
  eficaciaLaudo : Bool := false
  recursoExtraño : Bool := false
  negociacionAgotada : Bool := false
  acuerdoAlcanzado : Bool := false
  pactoVigencia : Bool := false
  vigenciaConvenioMantenida : Bool := false
  -- a5
  convenioNuevo : Bool := false
  deroga : Bool := false
  aspectosMantenidos : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.2 «para cada materia o grupo homogéneo de materias»: ¿qué materias forman un
  grupo homogéneo? -/
  grupoHomogeneo : Bool
  /-- a3.1 «se producirá en los términos que se hubiesen establecido en el propio convenio»:
  ¿el convenio fija los términos de la vigencia tras la denuncia? -/
  convenioFijaTerminos : Bool
  /-- a3.4 «con el fin de adaptarlos a las condiciones en las que… se desarrolle la
  actividad en el sector o en la empresa»: ¿la adaptación a las condiciones de la actividad
  legitima el acuerdo parcial? -/
  condicionesActividad : Bool
  /-- a3.5 «tendrán la vigencia que las partes determinen»: ¿la vigencia de los acuerdos
  parciales queda entregada a lo que las partes determinen (true) o sujeta a los límites del
  convenio (false)? -/
  vigenciaPorPacto : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .permiso, destinatario := "las partes negociadoras",
    texto := "Corresponde a las partes negociadoras establecer la duración de los convenios",
    supuesto := fun _ => true, conducta := fun s => s.pactoDuracion },
  { id := "1.n2", modalidad := .permiso,
    texto := "pudiendo eventualmente pactarse distintos periodos de vigencia para cada materia o grupo homogéneo de materias dentro del mismo convenio",
    supuesto := fun s => s.distintosPeriodos,
    conducta := fun s => s.distintosPeriodos && L.grupoHomogeneo },
  -- ref: ET arts. 87 y 88
  { id := "1.n3", modalidad := .permiso,
    destinatario := "los sujetos que reúnan los requisitos de legitimación previstos en los artículos 87 y 88",
    texto := "los sujetos que reúnan los requisitos de legitimación previstos en los artículos 87 y 88 podrán negociar su revisión",
    supuesto := fun s => s.vigenciaConvenio && s.legitimados,
    conducta := fun s => s.negociaRevision },
  -- a2
  { id := "2.n1", modalidad := .efecto,
    texto := "los convenios colectivos se prorrogarán de año en año si no mediara denuncia expresa de las partes",
    supuesto := fun s => !s.denunciaExpresa, conducta := fun s => s.prorrogado },
  { id := "2.n2", modalidad := .permiso, excepcionDe := ["2.n1"],
    texto := "Salvo pacto en contrario",
    supuesto := fun s => s.pactoEnContrario, conducta := fun s => s.pactoEnContrario },
  -- a3
  { id := "3.n1", modalidad := .definicion,
    texto := "La vigencia de un convenio colectivo, una vez denunciado y concluida la duración pactada, se producirá en los términos que se hubiesen establecido en el propio convenio",
    supuesto := fun s => s.denunciado && s.concluidaDuracion,
    conducta := fun s => s.vigenciaSegunConvenio && L.convenioFijaTerminos },
  { id := "3.n2", modalidad := .efecto,
    texto := "se mantendrá su vigencia",
    supuesto := fun s => s.negociandoRenovacion && !s.pactoRenovacion,
    conducta := fun s => s.vigenciaMantenida },
  { id := "3.n3", modalidad := .efecto,
    texto := "las cláusulas convencionales por las que se hubiera renunciado a la huelga durante la vigencia de un convenio decaerán a partir de su denuncia",
    supuesto := fun s => s.renunciaHuelga && s.denunciado,
    conducta := fun s => s.decaeRenuncia },
  { id := "3.n4", modalidad := .permiso, destinatario := "Las partes",
    texto := "Las partes podrán adoptar acuerdos parciales para la modificación de alguno o algunos de sus contenidos prorrogados",
    supuesto := fun s => s.acuerdoParcial,
    conducta := fun s => s.acuerdoParcial && L.condicionesActividad },
  { id := "3.n5", modalidad := .efecto,
    texto := "Estos acuerdos tendrán la vigencia que las partes determinen",
    supuesto := fun s => s.acuerdoParcial,
    conducta := fun s => s.vigenciaAcuerdo && L.vigenciaPorPacto },
  -- a4
  -- ref: ET art. 83
  -- NO FORMALIZADO: el fin «para solventar de manera efectiva las discrepancias existentes»
  -- es una cláusula de finalidad, no una regla autónoma.
  { id := "4.n1", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes deberán someterse a los procedimientos de mediación",
    supuesto := fun s => s.diasDesdeDenuncia ≥ anio && !s.nuevoConvenio,
    conducta := fun s => s.mediacion },
  { id := "4.n2", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes se someterán a los procedimientos de arbitraje",
    supuesto := fun s => s.pactoArbitraje, conducta := fun s => s.arbitraje },
  { id := "4.n3", modalidad := .efecto,
    texto := "el laudo arbitral tendrá la misma eficacia jurídica que los convenios colectivos",
    supuesto := fun s => s.laudo, conducta := fun s => s.eficaciaLaudo },
  -- ref: ET art. 91
  { id := "4.n4", modalidad := .prohibicion,
    texto := "solo será recurrible conforme al procedimiento y en base a los motivos establecidos en el artículo 91",
    supuesto := fun s => s.laudo, conducta := fun s => s.recursoExtraño },
  { id := "4.n5", modalidad := .efecto,
    texto := "se mantendrá la vigencia del convenio colectivo",
    supuesto := fun s => s.negociacionAgotada && !s.acuerdoAlcanzado && !s.pactoVigencia,
    conducta := fun s => s.vigenciaConvenioMantenida },
  -- a5
  { id := "5.n1", modalidad := .efecto,
    texto := "deroga en su integridad a este último",
    supuesto := fun s => s.convenioNuevo, conducta := fun s => s.deroga },
  -- La excepción es parcial (sólo los aspectos mantenido); el framework la trata como
  -- excepción total: si hay aspectos mantidos, se apaga 5.n1 y queda constancia en 5.n2.
  { id := "5.n2", modalidad := .efecto, excepcionDe := ["5.n1"],
    texto := "salvo los aspectos que expresamente se mantengan",
    supuesto := fun s => s.aspectosMantenidos, conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- a1 (sólo permisos: la conformidad es robusta en toda lectura)
example : veredictoConforme { pactoDuracion := true } = .robusto := by decide +kernel
example : veredictoConforme { distintosPeriodos := true } = .robusto := by decide +kernel
example : veredictoConforme { vigenciaConvenio := true, legitimados := true, negociaRevision := true } = .robusto := by decide +kernel

-- a2
example : veredictoEfecto "2.n1" { prorrogado := true } = .robusto := by decide +kernel
example : veredictoEfecto "2.n1" { denunciaExpresa := true, prorrogado := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "2.n1" { pactoEnContrario := true, prorrogado := true } = .contradictorio := by decide +kernel

-- a3
example : veredictoEfecto "3.n2" { negociandoRenovacion := true, vigenciaMantenida := true } = .robusto := by decide +kernel
example : veredictoEfecto "3.n3" { renunciaHuelga := true, denunciado := true, decaeRenuncia := true } = .robusto := by decide +kernel
example : veredictoEfecto "3.n5" { acuerdoParcial := true, vigenciaAcuerdo := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "3.n2" { negociandoRenovacion := true, pactoRenovacion := true, vigenciaMantenida := true } = .contradictorio := by decide +kernel

-- a4
example : veredictoConforme { diasDesdeDenuncia := anio, mediacion := false } = .contradictorio := by decide +kernel
example : veredictoConforme { diasDesdeDenuncia := anio, mediacion := true } = .robusto := by decide +kernel
example : veredictoConforme { laudo := true, recursoExtraño := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "4.n3" { laudo := true, eficaciaLaudo := true } = .robusto := by decide +kernel
example : veredictoEfecto "4.n5" { negociacionAgotada := true, vigenciaConvenioMantenida := true } = .robusto := by decide +kernel

-- a5
example : veredictoEfecto "5.n1" { convenioNuevo := true, deroga := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n1" { convenioNuevo := true, deroga := true, aspectosMantenidos := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "5.n2" { convenioNuevo := true, aspectosMantenidos := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n1" { convenioNuevo := false } = .contradictorio := by decide +kernel

end ET.A86
