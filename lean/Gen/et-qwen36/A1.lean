import LexBOE
/-!
# ET art. 1 — Ámbito de aplicación

Modelado:
* Las exclusiones del apartado 3 y la reserva del apartado 4 se tratan como `efecto`
  (consecuencia jurídica automática) que excepcionan la regla general de aplicación (1.n1).
* Los términos abiertos («pura y simplemente», «cometidos inherentes», «a título de
  amistad…», «En general», «orden público») son `Bool` de `Lectura`; los veredictos
  cuantifican sobre ellos.
* No hay obligaciones ni prohibiciones en el artículo, salvo el `derecho` económico del
  4.3, que puede infringirse.
-/

namespace ET.A1
open LexBOE

/-- Hechos de una situación de ámbito de aplicación. -/
structure Caso where
  -- 1
  prestacionVoluntaria : Bool := true
  serviciosRetribuidos : Bool := true
  cuentaAjena : Bool := true
  dependencia : Bool := true
  -- 2
  recibeServicios : Bool := false
  esETT : Bool := false
  cedeTrabajadores : Bool := false
  -- 3
  funcionarioPublico : Bool := false
  personalSectorPublico : Bool := false
  normasAdministrativas : Bool := false
  prestacionesPersonalesObligatorias : Bool := false
  consejero : Bool := false
  trabajoAmistad : Bool := false
  trabajoFamiliar : Bool := false
  asalariado : Bool := false
  convive : Bool := false
  parentesco : Bool := false
  operacionMercantil : Bool := false
  riesgoVentura : Bool := false
  relacionDistinta : Bool := false
  transportista : Bool := false
  titularAutorizacion : Bool := false
  vehiculoPropio : Bool := false
  -- 4
  trabajadorEspanol : Bool := false
  contratadoEnEspana : Bool := false
  empresaEspanola : Bool := false
  trabajoEnExtranjero : Bool := false
  derechosEconomicos : Bool := false
  -- 5
  unidadProductiva : Bool := false
  altaAutoridad : Bool := false
  actividadMar : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- 3.c) «se limite, pura y simplemente, al mero desempeño del cargo» -/
  consejeroPuraYSimplemente : Bool
  /-- 3.c) «solo comporte la realización de cometidos inherentes a tal cargo» -/
  cometidosInherentes : Bool
  /-- 3.d) «a título de amistad, benevolencia o buena vecindad» -/
  amistadBenevolencia : Bool
  /-- 3.g) «En general, todo trabajo que se efectúe en desarrollo de relación distinta» -/
  enGeneral : Bool
  /-- 4) «sin perjuicio de las normas de orden público aplicables en el lugar de trabajo» -/
  ordenPublicoLocal : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
      [true, false].map fun e => ⟨a, b, c, d, e⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .efecto,
    texto := "Esta ley será de aplicación a los trabajadores que voluntariamente presten sus servicios retribuidos por cuenta ajena y dentro del ámbito de organización y dirección de otra persona, física o jurídica, denominada empleador o empresario.",
    supuesto := fun s => s.prestacionVoluntaria && s.serviciosRetribuidos && s.cuentaAjena && s.dependencia,
    conducta := fun _ => true },
  { id := "2.n1", modalidad := .definicion,
    texto := "serán empresarios todas las personas, físicas o jurídicas, o comunidades de bienes que reciban la prestación de servicios de las personas referidas en el apartado anterior, así como de las personas contratadas para ser cedidas a empresas usuarias por empresas de trabajo temporal legalmente constituidas.",
    supuesto := fun s => s.recibeServicios || (s.esETT && s.cedeTrabajadores),
    conducta := fun _ => true },
  { id := "3.n1", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "La relación de servicio de los funcionarios públicos",
    supuesto := fun s => s.funcionarioPublico,
    conducta := fun _ => true },
  { id := "3.n2", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "la del personal al servicio de las Administraciones Públicas y demás entes, organismos y entidades del sector público, cuando, al amparo de una ley, dicha relación se regule por normas administrativas o estatutarias",
    supuesto := fun s => s.personalSectorPublico && s.normasAdministrativas,
    conducta := fun _ => true },
  { id := "3.n3", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "Las prestaciones personales obligatorias.",
    supuesto := fun s => s.prestacionesPersonalesObligatorias,
    conducta := fun _ => true },
  { id := "3.n4", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "La actividad que se limite, pura y simplemente, al mero desempeño del cargo de consejero o miembro de los órganos de administración en las empresas que revistan la forma jurídica de sociedad y siempre que su actividad en la empresa solo comporte la realización de cometidos inherentes a tal cargo.",
    supuesto := fun s => s.consejero && L.consejeroPuraYSimplemente && L.cometidosInherentes,
    conducta := fun _ => true },
  { id := "3.n5", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "Los trabajos realizados a título de amistad, benevolencia o buena vecindad.",
    supuesto := fun s => s.trabajoAmistad && L.amistadBenevolencia,
    conducta := fun _ => true },
  { id := "3.n6", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "Los trabajos familiares",
    supuesto := fun s => s.trabajoFamiliar,
    conducta := fun _ => true },
  { id := "3.n7", modalidad := .efecto, excepcionDe := ["3.n6"],
    texto := "salvo que se demuestre la condición de asalariados de quienes los llevan a cabo.",
    supuesto := fun s => s.trabajoFamiliar && s.asalariado,
    conducta := fun _ => true },
  { id := "3.n8", modalidad := .definicion,
    texto := "Se considerarán familiares, a estos efectos, siempre que convivan con el empresario, el cónyuge, los descendientes, ascendientes y demás parientes por consanguinidad o afinidad, hasta el segundo grado inclusive y, en su caso, por adopción.",
    supuesto := fun s => s.convive && s.parentesco,
    conducta := fun _ => true },
  { id := "3.n9", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "La actividad de las personas que intervengan en operaciones mercantiles por cuenta de uno o más empresarios, siempre que queden personalmente obligados a responder del buen fin de la operación asumiendo el riesgo y ventura de la misma.",
    supuesto := fun s => s.operacionMercantil && s.riesgoVentura,
    conducta := fun _ => true },
  { id := "3.n10", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "En general, todo trabajo que se efectúe en desarrollo de relación distinta de la que define el apartado 1.",
    supuesto := fun s => s.relacionDistinta && L.enGeneral,
    conducta := fun _ => true },
  { id := "3.n11", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "se entenderá excluida del ámbito laboral la actividad de las personas prestadoras del servicio de transporte al amparo de autorizaciones administrativas de las que sean titulares, realizada, mediante el correspondiente precio, con vehículos comerciales de servicio público cuya propiedad o poder directo de disposición ostenten",
    supuesto := fun s => s.transportista && s.titularAutorizacion && s.vehiculoPropio,
    conducta := fun _ => true },
  { id := "4.n1", modalidad := .efecto,
    texto := "La legislación laboral española será de aplicación al trabajo que presten los trabajadores españoles contratados en España al servicio de empresas españolas en el extranjero",
    supuesto := fun s => s.trabajadorEspanol && s.contratadoEnEspana && s.empresaEspanola && s.trabajoEnExtranjero,
    conducta := fun _ => true },
  { id := "4.n2", modalidad := .efecto, excepcionDe := ["4.n1"],
    texto := "sin perjuicio de las normas de orden público aplicables en el lugar de trabajo.",
    supuesto := fun s => s.trabajadorEspanol && s.contratadoEnEspana && s.empresaEspanola && s.trabajoEnExtranjero && L.ordenPublicoLocal,
    conducta := fun _ => true },
  { id := "4.n3", modalidad := .derecho, destinatario := "Dichos trabajadores",
    texto := "Dichos trabajadores tendrán, al menos, los derechos económicos que les corresponderían de trabajar en territorio español.",
    supuesto := fun s => s.trabajadorEspanol && s.contratadoEnEspana && s.empresaEspanola && s.trabajoEnExtranjero,
    conducta := fun s => s.derechosEconomicos },
  { id := "5.n1", modalidad := .definicion,
    texto := "se considera centro de trabajo la unidad productiva con organización específica, que sea dada de alta, como tal, ante la autoridad laboral.",
    supuesto := fun s => s.unidadProductiva && s.altaAutoridad,
    conducta := fun _ => true },
  { id := "5.n2", modalidad := .definicion,
    texto := "se considerará como centro de trabajo el buque",
    supuesto := fun s => s.actividadMar,
    conducta := fun _ => true },
  { id := "5.n3", modalidad := .definicion,
    texto := "entendiéndose situado en la provincia donde radique su puerto de base.",
    supuesto := fun s => s.actividadMar,
    conducta := fun _ => true }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- Apartado 1
/-- Relación laboral típica: la ley se aplica en toda lectura. -/
example : veredictoEfecto "1.n1" { } = .robusto := by decide +kernel

/-- Sin voluntariedad: no hay aplicación en ninguna lectura. -/
example : veredictoEfecto "1.n1" { prestacionVoluntaria := false } = .contradictorio := by decide +kernel

/-- Funcionario público: la exclusión 3.n1 bloquea 1.n1 en toda lectura. -/
example : veredictoEfecto "1.n1" { funcionarioPublico := true } = .contradictorio := by decide +kernel

-- Apartado 2
/-- Recibe servicios: la definición de empresario no infringe. -/
example : veredictoConforme { recibeServicios := true } = .robusto := by decide +kernel

/-- No recibe servicios: conforme igualmente (definición). -/
example : veredictoConforme { recibeServicios := false } = .robusto := by decide +kernel

/-- ETT que cede trabajadores: conforme. -/
example : veredictoConforme { esETT := true, cedeTrabajadores := true } = .robusto := by decide +kernel

-- Apartado 3
/-- Funcionario: la exclusión se produce en toda lectura. -/
example : veredictoEfecto "3.n1" { funcionarioPublico := true } = .robusto := by decide +kernel

/-- Consejero: la exclusión depende de cómo se lean «pura y simplemente» y «cometidos inherentes». -/
example : veredictoEfecto "3.n4" { consejero := true } = .interpretativo := by decide +kernel

/-- Trabajo familiar no asalariado: excluido en toda lectura. -/
example : veredictoEfecto "3.n6" { trabajoFamiliar := true } = .robusto := by decide +kernel

/-- Trabajo familiar asalariado: la excepción 3.n7 bloquea la exclusión en toda lectura. -/
example : veredictoEfecto "3.n6" { trabajoFamiliar := true, asalariado := true } = .contradictorio := by decide +kernel

/-- Relación distinta: la exclusión general depende de la lectura de «En general». -/
example : veredictoEfecto "3.n10" { relacionDistinta := true } = .interpretativo := by decide +kernel

-- Apartado 4
/-- Trabajador español en el extranjero: la aplicación depende de la lectura de «orden público». -/
example : veredictoEfecto "4.n1"
    { trabajadorEspanol := true, contratadoEnEspana := true, empresaEspanola := true,
      trabajoEnExtranjero := true } = .interpretativo := by decide +kernel

/-- Sin derechos económicos: se infringe el derecho del 4.3 en toda lectura. -/
example : veredictoConforme
    { trabajadorEspanol := true, contratadoEnEspana := true, empresaEspanola := true,
      trabajoEnExtranjero := true, derechosEconomicos := false } = .contradictorio := by decide +kernel

/-- Con derechos económicos: conforme en toda lectura. -/
example : veredictoConforme
    { trabajadorEspanol := true, contratadoEnEspana := true, empresaEspanola := true,
      trabajoEnExtranjero := true, derechosEconomicos := true } = .robusto := by decide +kernel

-- Apartado 5
/-- Unidad productiva dada de alta: definición, no infringe. -/
example : veredictoConforme { unidadProductiva := true, altaAutoridad := true } = .robusto := by decide +kernel

/-- Actividad en el mar: definición, no infringe. -/
example : veredictoConforme { actividadMar := true } = .robusto := by decide +kernel

/-- Ambas definiciones a la vez: conforme. -/
example : veredictoConforme
    { actividadMar := true, unidadProductiva := true, altaAutoridad := true } = .robusto := by decide +kernel

end ET.A1
