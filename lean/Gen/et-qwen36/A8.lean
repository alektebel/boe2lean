import LexBOE
/-!
# ET art. 8 — Forma del contrato

Modelado:
* Duraciones en días; «semana» = 7 días (aproximación del formalizador).
* «Constar por escrito» se captura con un único Bool `constaPorEscrito`; el conjunto de
  contratos que deben ser escritos se calcula con `exigeFormaEscrita` (a8.2).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A8
open LexBOE

def semana : Nat := 7

/-- Hechos de una situación sobre la forma del contrato. -/
structure Caso where
  -- a8.1
  hayContrato : Bool := false
  celebradoPorEscrito : Bool := false
  celebradoDePalabra : Bool := false
  prestaServicio : Bool := false
  retribucion : Bool := false
  cuentaAjena : Bool := false
  dependencia : Bool := false
  -- a8.2
  exigidoPorDisposicionLegal : Bool := false
  contratoPracticas : Bool := false
  contratoFormacionAprendizaje : Bool := false
  contratoTiempoParcial : Bool := false
  contratoFijoDiscontinuo : Bool := false
  contratoRelevo : Bool := false
  contratoObraServicio : Bool := false
  contratoTiempoDeterminado : Bool := false
  duracionContrato : Nat := 0            -- días
  pescador : Bool := false
  trabajoADistancia : Bool := false
  trabajadoEnExtranjero : Bool := false
  constaPorEscrito : Bool := false
  pruebaEnContrario : Bool := false
  algunaParteExigeEscrito : Bool := false
  -- a8.3
  comunicado : Bool := false
  diasHastaComunicacion : Nat := 0       -- días desde la concertación
  -- a8.4
  altaDireccion : Bool := false
  copiaBasicaEntregada : Bool := false
  diasHastaEntrega : Nat := 0            -- días desde la formalización
  copiaContieneTodosLosDatos : Bool := false
  copiaOmiteDatos : Bool := false
  datosOmitidosSonIdentificativos : Bool := false
  tratamientoProtegido : Bool := false
  copiaFirmada : Bool := false
  copiaEnviadaOficinaEmpleo : Bool := false
  existeRepresentacionLegal : Bool := false
  tieneAccesoCopiaBasica : Bool := false
  observaSigilo : Bool := false
  usaDocumentacionFinesDistintos : Bool := false
  -- a8.5
  inicioRelacion : Bool := false
  modificacionElementos : Bool := false
  elementosEnContratoEscrito : Bool := false
  informadoPorEscrito : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a8.4 «y cualquier otro que, de acuerdo con la Ley Orgánica 1/1982, de 5 de mayo, de
  protección civil del derecho al honor, a la intimidad personal y familiar y a la propia
  imagen, pudiera afectar a la intimidad personal»: ¿el dato omitido afecta a la intimidad? -/
  afectaIntimidad : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

/-- ¿El contrato debe constar por escrito? (a8.2, párrafos 1 y 2). -/
def exigeFormaEscrita (s : Caso) : Bool :=
  s.exigidoPorDisposicionLegal || s.contratoPracticas || s.contratoFormacionAprendizaje ||
    s.contratoTiempoParcial || s.contratoFijoDiscontinuo || s.contratoRelevo ||
    s.contratoObraServicio ||
    (s.contratoTiempoDeterminado && s.duracionContrato > 4 * semana) ||
    s.pescador || s.trabajoADistancia || s.trabajadoEnExtranjero

def normas (L : Lectura) : Normas Caso := [
  -- a8.1
  { id := "1.n1", modalidad := .permiso,
    texto := "El contrato de trabajo se podrá celebrar por escrito o de palabra",
    supuesto := fun _ => true,
    conducta := fun s => s.celebradoPorEscrito || s.celebradoDePalabra },
  { id := "1.n2", modalidad := .definicion,
    texto := "Se presumirá existente entre todo el que presta un servicio por cuenta y dentro del ámbito de organización y dirección de otro y el que lo recibe a cambio de una retribución a aquel",
    supuesto := fun s => s.prestaServicio && s.retribucion && s.cuentaAjena && s.dependencia,
    conducta := fun s => s.hayContrato },
  -- a8.2
  { id := "2.n1", modalidad := .obligacion,
    texto := "Deberán constar por escrito los contratos de trabajo cuando así lo exija una disposición legal",
    supuesto := fun s => s.exigidoPorDisposicionLegal,
    conducta := fun s => s.constaPorEscrito },
  { id := "2.n2", modalidad := .obligacion,
    texto := "en todo caso, los de prácticas y para la formación y el aprendizaje, los contratos a tiempo parcial, fijos-discontinuos y de relevo y los contratos para la realización de una obra o servicio determinado",
    supuesto := fun s => s.contratoPracticas || s.contratoFormacionAprendizaje ||
      s.contratoTiempoParcial || s.contratoFijoDiscontinuo || s.contratoRelevo ||
      s.contratoObraServicio,
    conducta := fun s => s.constaPorEscrito },
  { id := "2.n3", modalidad := .obligacion,
    texto := "también constarán por escrito los contratos por tiempo determinado cuya duración sea superior a cuatro semanas",
    supuesto := fun s => s.contratoTiempoDeterminado && s.duracionContrato > 4 * semana,
    conducta := fun s => s.constaPorEscrito },
  { id := "2.n4", modalidad := .obligacion,
    texto := "Deberán constar igualmente por escrito los contratos de trabajo de los pescadores, de los trabajadores que trabajen a distancia y de los trabajadores contratados en España al servicio de empresas españolas en el extranjero",
    supuesto := fun s => s.pescador || s.trabajoADistancia || s.trabajadoEnExtranjero,
    conducta := fun s => s.constaPorEscrito },
  { id := "2.n5", modalidad := .efecto,
    texto := "el contrato de trabajo se presumirá celebrado por tiempo indefinido y a jornada completa",
    supuesto := fun s => exigeFormaEscrita s && !s.constaPorEscrito,
    conducta := fun _ => true },
  { id := "2.n6", modalidad := .efecto, excepcionDe := ["2.n5"],
    texto := "salvo prueba en contrario que acredite su naturaleza temporal o el carácter a tiempo parcial de los servicios",
    supuesto := fun s => s.pruebaEnContrario,
    conducta := fun _ => true },
  { id := "2.n7", modalidad := .permiso, destinatario := "Cualquiera de las partes",
    texto := "Cualquiera de las partes podrá exigir que el contrato se formalice por escrito, incluso durante el transcurso de la relación laboral",
    supuesto := fun s => s.hayContrato,
    conducta := fun s => s.algunaParteExigeEscrito },
  -- a8.3
  -- ref: «en los términos que reglamentariamente se determinen» (reglamento, no formalizado)
  { id := "3.n1", modalidad := .obligacion, destinatario := "El empresario",
    texto := "está obligado a comunicar a la oficina pública de empleo, en el plazo de los diez días siguientes a su concertación y en los términos que reglamentariamente se determinen, el contenido de los contratos de trabajo que celebre o las prórrogas de los mismos, deban o no formalizarse por escrito",
    supuesto := fun s => s.hayContrato,
    conducta := fun s => s.comunicado && s.diasHastaComunicacion <= 10 },
  -- a8.4
  -- NO FORMALIZADO: «Con el fin de comprobar la adecuación del contenido del contrato a la
  -- legalidad vigente» es una cláusula de finalidad, no una regla con supuesto y conducta.
  { id := "4.n1", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario entregará a la representación legal de los trabajadores una copia básica de todos los contratos que deban celebrarse por escrito",
    supuesto := fun s => s.hayContrato && exigeFormaEscrita s,
    conducta := fun s => s.copiaBasicaEntregada },
  { id := "4.n2", modalidad := .obligacion, excepcionDe := ["4.n1"],
    texto := "a excepción de los contratos de relación laboral especial de alta dirección sobre los que se establece el deber de notificación a la representación legal de los trabajadores",
    supuesto := fun s => s.altaDireccion,
    conducta := fun _ => true },
  { id := "4.n3", modalidad := .obligacion,
    texto := "esta copia básica contendrá todos los datos del contrato",
    supuesto := fun s => s.copiaBasicaEntregada,
    conducta := fun s => s.copiaContieneTodosLosDatos },
  -- ref: Ley Orgánica 1/1982, de 5 de mayo (protección civil del derecho al honor…)
  { id := "4.n4", modalidad := .obligacion, excepcionDe := ["4.n3"],
    texto := "a excepción del número del documento nacional de identidad o del número de identidad de extranjero, el domicilio, el estado civil, y cualquier otro que, de acuerdo con la Ley Orgánica 1/1982, de 5 de mayo, de protección civil del derecho al honor, a la intimidad personal y familiar y a la propia imagen, pudiera afectar a la intimidad personal",
    supuesto := fun s => s.copiaOmiteDatos &&
      (s.datosOmitidosSonIdentificativos || L.afectaIntimidad),
    conducta := fun _ => true },
  -- ref: normativa aplicable en materia de protección de datos
  { id := "4.n5", modalidad := .obligacion,
    texto := "El tratamiento de la información facilitada estará sometido a los principios y garantías previstos en la normativa aplicable en materia de protección de datos",
    supuesto := fun s => s.copiaBasicaEntregada,
    conducta := fun s => s.tratamientoProtegido },
  { id := "4.n6", modalidad := .obligacion, destinatario := "el empresario",
    texto := "La copia básica se entregará por el empresario, en plazo no superior a diez días desde la formalización del contrato, a los representantes legales de los trabajadores",
    supuesto := fun s => s.copiaBasicaEntregada,
    conducta := fun s => s.copiaBasicaEntregada && s.diasHastaEntrega <= 10 },
  { id := "4.n7", modalidad := .obligacion,
    destinatario := "los representantes legales de los trabajadores",
    texto := "quienes la firmarán a efectos de acreditar que se ha producido la entrega",
    supuesto := fun s => s.copiaBasicaEntregada,
    conducta := fun s => s.copiaFirmada },
  { id := "4.n8", modalidad := .obligacion,
    texto := "dicha copia básica se enviará a la oficina de empleo",
    supuesto := fun s => s.copiaBasicaEntregada,
    conducta := fun s => s.copiaEnviadaOficinaEmpleo },
  { id := "4.n9", modalidad := .obligacion,
    texto := "Cuando no exista representación legal de los trabajadores también deberá formalizarse copia básica y remitirse a la oficina de empleo",
    supuesto := fun s => !s.existeRepresentacionLegal && s.hayContrato && exigeFormaEscrita s,
    conducta := fun s => s.copiaEnviadaOficinaEmpleo },
  -- ref: órganos de participación institucional que reglamentariamente tengan tales facultades
  { id := "4.n10", modalidad := .obligacion,
    destinatario := "Los representantes de la Administración, así como los de las organizaciones sindicales y de las asociaciones empresariales",
    texto := "observarán sigilo profesional",
    supuesto := fun s => s.tieneAccesoCopiaBasica,
    conducta := fun s => s.observaSigilo },
  { id := "4.n11", modalidad := .prohibicion,
    destinatario := "Los representantes de la Administración, así como los de las organizaciones sindicales y de las asociaciones empresariales",
    texto := "no pudiendo utilizar dicha documentación para fines distintos de los que motivaron su conocimiento",
    supuesto := fun s => s.tieneAccesoCopiaBasica,
    conducta := fun s => s.usaDocumentacionFinesDistintos },
  -- a8.5
  -- ref: «en los términos y plazos que se establezcan reglamentariamente»
  { id := "5.n1", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa debe informar por escrito a la persona trabajadora y a su representación legal, en los términos y plazos que se establezcan reglamentariamente, sobre los elementos esenciales de su relación laboral",
    supuesto := fun s => (s.inicioRelacion || s.modificacionElementos) && !s.elementosEnContratoEscrito,
    conducta := fun s => s.informadoPorEscrito }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Contrato celebrado de palabra: forma permitida, conforme en toda lectura. -/
example : veredictoConforme { celebradoDePalabra := true } = .robusto := by decide +kernel

/-- Contrato celebrado por escrito: también conforme. -/
example : veredictoConforme { celebradoPorEscrito := true } = .robusto := by decide +kernel

/-- Relación de trabajo (servicio retribuido por cuenta ajena y bajo dependencia): la
presunción de existencia es una definicion, que nunca infringe. -/
example : veredictoConforme
    { prestaServicio := true, retribucion := true, cuentaAjena := true, dependencia := true }
    = .robusto := by decide +kernel

/-- Contrato a tiempo parcial sin escrito: se presume indefinido y a jornada completa. -/
example : veredictoEfecto "2.n5" { contratoTiempoParcial := true } = .robusto :=
  by decide +kernel

/-- …salvo prueba en contrario: entonces la presunción no se produce. -/
example : veredictoEfecto "2.n5"
    { contratoTiempoParcial := true, pruebaEnContrario := true } = .contradictorio :=
  by decide +kernel

/-- Contrato temporal de 35 días (> 4 semanas) sin escrito: infracción de 2.n3. -/
example : veredictoConforme
    { contratoTiempoDeterminado := true, duracionContrato := 35 } = .contradictorio :=
  by decide +kernel

/-- Contrato temporal de exactamente 28 días (4 semanas): no debe ser escrito, conforme. -/
example : veredictoConforme
    { contratoTiempoDeterminado := true, duracionContrato := 28 } = .robusto :=
  by decide +kernel

/-- Contrato de pescador sin escrito: infracción de 2.n4. -/
example : veredictoConforme { pescador := true } = .contradictorio := by decide +kernel

/-- Contrato comunicado en 5 días: dentro del plazo de diez, conforme. -/
example : veredictoConforme
    { hayContrato := true, comunicado := true, diasHastaComunicacion := 5 } = .robusto :=
  by decide +kernel

/-- Contrato no comunicado tras 15 días: infracción de 3.n1. -/
example : veredictoConforme
    { hayContrato := true, diasHastaComunicacion := 15 } = .contradictorio :=
  by decide +kernel

/-- Contrato comunicado en 11 días: fuera del plazo, infracción. -/
example : veredictoConforme
    { hayContrato := true, comunicado := true, diasHastaComunicacion := 11 } = .contradictorio :=
  by decide +kernel

/-- Sin contrato celebrado no hay deber de comunicación: conforme. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- Contrato por escrito con copia básica completa, entregada en plazo, firmada y enviada:
conforme en toda lectura. -/
example : veredictoConforme
    { hayContrato := true, contratoTiempoParcial := true, constaPorEscrito := true,
      copiaBasicaEntregada := true, diasHastaEntrega := 5, copiaContieneTodosLosDatos := true,
      tratamientoProtegido := true, copiaFirmada := true, copiaEnviadaOficinaEmpleo := true,
      existeRepresentacionLegal := true, comunicado := true, diasHastaComunicacion := 5 }
    = .robusto := by decide +kernel

/-- Copia básica entregada con 15 días: infracción del plazo de 4.n6. -/
example : veredictoConforme
    { hayContrato := true, contratoTiempoParcial := true, constaPorEscrito := true,
      copiaBasicaEntregada := true, diasHastaEntrega := 15, copiaContieneTodosLosDatos := true,
      tratamientoProtegido := true, copiaFirmada := true, copiaEnviadaOficinaEmpleo := true,
      existeRepresentacionLegal := true, comunicado := true, diasHastaComunicacion := 5 }
    = .contradictorio := by decide +kernel

/-- Contrato de alta dirección: la entrega de copia básica está exceptuada (4.n2). -/
example : veredictoConforme
    { hayContrato := true, contratoTiempoParcial := true, constaPorEscrito := true,
      altaDireccion := true, existeRepresentacionLegal := true, comunicado := true,
      diasHastaComunicacion := 5 } = .robusto := by decide +kernel

/-- Copia básica que omite un dato no identificativo: sólo se exceptúa si «pudiera afectar a
la intimidad personal»; el resto de obligaciones se cumple. -/
example : veredictoConforme
    { copiaBasicaEntregada := true, copiaContieneTodosLosDatos := false, copiaOmiteDatos := true,
      datosOmitidosSonIdentificativos := false, tratamientoProtegido := true,
      copiaFirmada := true, copiaEnviadaOficinaEmpleo := true } = .interpretativo :=
  by decide +kernel

/-- Uso de la copia básica para fines distintos: infracción de la prohibición 4.n11. -/
example : veredictoConforme
    { tieneAccesoCopiaBasica := true, usaDocumentacionFinesDistintos := true,
      observaSigilo := true } = .contradictorio := by decide +kernel

/-- Acceso a la copia básica sin observar sigilo profesional: infracción de 4.n10. -/
example : veredictoConforme
    { tieneAccesoCopiaBasica := true, observaSigilo := false } = .contradictorio :=
  by decide +kernel

/-- Inicio de la relación con información por escrito: conforme. -/
example : veredictoConforme
    { inicioRelacion := true, informadoPorEscrito := true } = .robusto := by decide +kernel

/-- Inicio de la relación sin informar: infracción de 5.n1. -/
example : veredictoConforme { inicioRelacion := true } = .contradictorio := by decide +kernel

/-- Modificación de elementos que ya figuran en el contrato escrito: no hay deber de informar.
-/
example : veredictoConforme
    { modificacionElementos := true, elementosEnContratoEscrito := true } = .robusto :=
  by decide +kernel

/-- Modificación de elementos no recogidos en el contrato, sin informar: infracción. -/
example : veredictoConforme { modificacionElementos := true } = .contradictorio :=
  by decide +kernel

end ET.A8
