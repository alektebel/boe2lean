import LexBOE
/-!
# ET art. 42 — Subcontratación de obras y servicios

Modelado:
* Duraciones en días; «año» = 365 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las referencias a otros artículos o laws (art. 64, 81, 84, título III) no se formalizan;
  se mencionan en comentarios.
-/

namespace ET.A42
open LexBOE

def anio : Nat := 365

/-- Hechos de una situación de subcontratación. -/
structure Caso where
  -- a42.1
  contrataObraOServicio : Bool := false
  comprobacionRealizada : Bool := false
  certificacionRecabada : Bool := false
  certificacionLibrada : Bool := false
  solicitudCertificacion : Bool := false
  diasDesdeSolicitud : Nat := 0
  -- a42.2
  obligacionesSSContraidas : Bool := false
  obligacionesSalarialesContraidas : Bool := false
  diasDesdeTerminacion : Nat := 0
  viviendaPropietario : Bool := false
  noActividadEmpresarial : Bool := false
  -- a42.3
  trabajadoresContratista : Bool := false
  trabajadoresInformados : Bool := false
  informacionAntesDeInicio : Bool := false
  informacionCompleta : Bool := false
  informacionTGSSRealizada : Bool := false
  -- a42.4
  contratoConContratista : Bool := false
  informaRazonSocial : Bool := false
  informaObjetoDuracion : Bool := false
  informaLugar : Bool := false
  informaNumeroTrabajadores : Bool := false
  informaMedidasPrevencion : Bool := false
  compartanCentroContinuado : Bool := false
  disponeLibroRegistro : Bool := false
  libroADispocion : Bool := false
  -- a42.5
  contratistaInformaRLT : Bool := false
  -- a42.6
  otroConvenioSectorial : Bool := false
  convenioPropio : Bool := false
  -- a42.7
  trabajadoresSinRepresentacion : Bool := false
  compartanCentroTrabajo : Bool := false
  reclamacionesPropiaEmpresa : Bool := false
  -- a42.8
  seReunen : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a42.1 «correspondientes a la propia actividad de aquellas»: ¿la obra o servicio
  contratado corresponde a la propia actividad de la empresa? -/
  correspondeActividadPropia : Bool
  /-- a42.1 «en los términos que reglamentariamente se establezcan»: ¿la certificación
  se ajusta a los términos reglamentarios? -/
  terminosReglamentariosSS : Bool
  /-- a42.2 «De las obligaciones de naturaleza salarial»: ¿qué obligaciones son
  «de naturaleza salarial»? -/
  naturalezaSalarial : Bool
  /-- a42.3 «en los términos que reglamentariamente se determinen»: ¿la información a la
  TGSS se ajusta a los términos reglamentarios? -/
  terminosReglamentariosTGSS : Bool
  /-- a42.4.d «En su caso»: ¿debe informarse del número de personas trabajadoras? -/
  enSuCaso : Bool
  /-- a42.4 «compartan de forma continuada un mismo centro de trabajo»: ¿se comparte
  de forma continuada? -/
  deFormaContinuada : Bool
  /-- a42.6 «salvo que exista otro convenio sectorial aplicable conforme a lo dispuesto
  en el título III»: ¿existe otro convenio sectorial aplicable? -/
  otroConvenioAplicable : Bool
  /-- a42.7 «cuestiones relativas a las condiciones de ejecución de la actividad laboral»:
  ¿las cuestiones son relativas a las condiciones de ejecución? -/
  cuestionesEjecucion : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
    [true, false].flatMap fun e => [true, false].flatMap fun f =>
    [true, false].flatMap fun g => [true, false].map fun h =>
    ⟨a, b, c, d, e, f, g, h⟩

def normas (L : Lectura) : Normas Caso := [
  -- a42.1
  { id := "1.n1", modalidad := .obligacion, destinatario := "Las empresas",
    texto := "deberán comprobar que dichas contratistas están al corriente en el pago de las cuotas de la Seguridad Social",
    supuesto := fun s => s.contrataObraOServicio && L.correspondeActividadPropia,
    conducta := fun s => s.comprobacionRealizada },
  { id := "1.n2", modalidad := .obligacion, destinatario := "Las empresas",
    texto := "recabarán por escrito, con identificación de la empresa afectada, certificación negativa por descubiertos en la Tesorería General de la Seguridad Social",
    supuesto := fun s => s.contrataObraOServicio && L.correspondeActividadPropia,
    conducta := fun s => s.certificacionRecabada },
  { id := "1.n3", modalidad := .obligacion, destinatario := "la Tesorería General de la Seguridad Social",
    texto := "deberá librar inexcusablemente dicha certificación en el término de treinta días improrrogables y en los términos que reglamentariamente se establezcan",
    supuesto := fun s => s.solicitudCertificacion && L.terminosReglamentariosSS,
    conducta := fun s => s.certificacionLibrada },
  { id := "1.n4", modalidad := .efecto,
    texto := "Transcurrido este plazo, quedará exonerada de responsabilidad la empresa solicitante",
    supuesto := fun s => s.solicitudCertificacion && s.diasDesdeSolicitud ≥ 30,
    conducta := fun _ => true },
  -- a42.2
  { id := "2.n1", modalidad := .efecto,
    texto := "responderá solidariamente de las obligaciones referidas a la Seguridad Social contraídas por los contratistas y subcontratistas durante el periodo de vigencia de la contrata",
    supuesto := fun s => s.obligacionesSSContraidas && s.diasDesdeTerminacion ≤ 3 * anio,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .efecto, excepcionDe := ["2.n1"],
    texto := "salvo el transcurso del plazo antes señalado respecto a la Seguridad Social",
    supuesto := fun s => s.solicitudCertificacion && s.diasDesdeSolicitud ≥ 30,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .efecto,
    texto := "responderá solidariamente durante el año siguiente a la finalización del encargo",
    supuesto := fun s => s.obligacionesSalarialesContraidas && L.naturalezaSalarial && s.diasDesdeTerminacion ≤ anio,
    conducta := fun _ => true },
  -- ref: ET art. 42.2, 2º párrafo: exclusión de responsabilidad (lex specialis no marcada)
  { id := "2.n4", modalidad := .efecto, excepcionDe := ["2.n1", "2.n3"], implicita := true,
    texto := "No habrá responsabilidad por los actos de la contratista cuando la actividad contratada se refiera exclusivamente a la construcción o reparación que pueda contratar una persona respecto de su vivienda, así como cuando el propietario o propietaria de la obra o industria no contrate su realización por razón de una actividad empresarial",
    supuesto := fun s => s.viviendaPropietario || s.noActividadEmpresarial,
    conducta := fun _ => true },
  -- a42.3
  { id := "3.n1", modalidad := .obligacion, destinatario := "su empresa",
    texto := "deberán ser informadas por escrito por su empresa de la identidad de la empresa principal para la cual estén prestando servicios en cada momento",
    supuesto := fun s => s.trabajadoresContratista,
    conducta := fun s => s.trabajadoresInformados },
  { id := "3.n2", modalidad := .obligacion,
    texto := "Dicha información deberá facilitarse antes del inicio de la respectiva prestación de servicios",
    supuesto := fun s => s.trabajadoresContratista,
    conducta := fun s => s.informacionAntesDeInicio },
  { id := "3.n3", modalidad := .obligacion,
    texto := "incluirá el nombre o razón social de la empresa principal, su domicilio social y su número de identificación fiscal",
    supuesto := fun s => s.trabajadoresContratista,
    conducta := fun s => s.informacionCompleta },
  { id := "3.n4", modalidad := .obligacion, destinatario := "la contratista o subcontratista",
    texto := "deberán informar de la identidad de la empresa principal a la Tesorería General de la Seguridad Social en los términos que reglamentariamente se determinen",
    supuesto := fun s => s.trabajadoresContratista && L.terminosReglamentariosTGSS,
    conducta := fun s => s.informacionTGSSRealizada },
  -- a42.4
  -- ref: ET art. 64 (información sobre previsiones en materia de subcontratación)
  { id := "4.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "deberá informar a la representación legal de las personas trabajadoras sobre los siguientes extremos",
    supuesto := fun s => s.contratoConContratista,
    conducta := fun s => s.informaRazonSocial && s.informaObjetoDuracion && s.informaLugar &&
      (!L.enSuCaso || s.informaNumeroTrabajadores) && s.informaMedidasPrevencion },
  { id := "4.n2", modalidad := .obligacion, destinatario := "la primera",
    texto := "la primera deberá disponer de un libro registro en el que se refleje la información anterior respecto de todas las empresas citadas",
    supuesto := fun s => s.compartanCentroContinuado && L.deFormaContinuada,
    conducta := fun s => s.disponeLibroRegistro },
  { id := "4.n3", modalidad := .obligacion, destinatario := "la representación legal de las personas trabajadoras",
    texto := "Dicho libro estará a disposición de la representación legal de las personas trabajadoras",
    supuesto := fun s => s.disponeLibroRegistro,
    conducta := fun s => s.libroADispocion },
  -- a42.5
  { id := "5.n1", modalidad := .obligacion, destinatario := "La empresa contratista o subcontratista",
    texto := "deberá informar igualmente a la representación legal de las personas trabajadoras, antes del inicio de la ejecución de la contrata, sobre los mismos extremos a que se refieren el apartado 3 y las letras b) a e) del apartado 4",
    supuesto := fun s => s.contratoConContratista,
    conducta := fun s => s.contratistaInformaRLT },
  -- a42.6
  { id := "6.n1", modalidad := .definicion,
    texto := "El convenio colectivo de aplicación para las empresas contratistas y subcontratistas será el del sector de la actividad desarrollada en la contrata o subcontrata, con independencia de su objeto social o forma jurídica",
    supuesto := fun s => s.contratoConContratista,
    conducta := fun _ => true },
  { id := "6.n2", modalidad := .efecto, excepcionDe := ["6.n1"],
    texto := "salvo que exista otro convenio sectorial aplicable conforme a lo dispuesto en el título III",
    supuesto := fun s => s.otroConvenioSectorial && L.otroConvenioAplicable,
    conducta := fun _ => true },
  -- ref: ET art. 84 (términos del convenio propio)
  { id := "6.n3", modalidad := .efecto, excepcionDe := ["6.n1"],
    texto := "cuando la empresa contratista o subcontratista cuente con un convenio propio, se aplicará este, en los términos que resulten del artículo 84",
    supuesto := fun s => s.convenioPropio,
    conducta := fun _ => true },
  -- a42.7
  { id := "7.n1", modalidad := .derecho,
    texto := "tendrán derecho a formular a la representación legal de personas trabajadoras de la empresa principal cuestiones relativas a las condiciones de ejecución de la actividad laboral, mientras compartan centro de trabajo y carezcan de representación",
    supuesto := fun s => s.trabajadoresContratista && s.trabajadoresSinRepresentacion && s.compartanCentroTrabajo && L.cuestionesEjecucion,
    conducta := fun _ => true },
  { id := "7.n2", modalidad := .efecto, excepcionDe := ["7.n1"],
    texto := "no será de aplicación a las reclamaciones de la persona trabajadora respecto de la empresa de la que depende",
    supuesto := fun s => s.reclamacionesPropiaEmpresa,
    conducta := fun _ => true },
  -- a42.8
  -- ref: ET art. 81 (términos de la reunión)
  { id := "8.n1", modalidad := .permiso,
    texto := "podrán reunirse a efectos de coordinación entre ellos y en relación con las condiciones de ejecución de la actividad laboral en los términos previstos en el artículo 81",
    supuesto := fun s => s.compartanCentroContinuado && L.deFormaContinuada,
    conducta := fun s => s.seReunen },
  -- NO FORMALIZADO: el «en su caso» de 8.n2 no se modela como Lectura porque la norma es
  -- una definicion que nunca infringe y remite a la legislación vigente y a los convenios.
  { id := "8.n2", modalidad := .definicion,
    texto := "La capacidad de representación y ámbito de actuación de la representación de las personas trabajadoras, así como su crédito horario, vendrán determinados por la legislación vigente y, en su caso, por los convenios colectivos de aplicación",
    supuesto := fun _ => true,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

/-- Transcurridos 30 días desde la solicitud, la empresa solicitante queda exonerada. -/
example : veredictoEfecto "1.n4" { solicitudCertificacion := true, diasDesdeSolicitud := 30 } = .robusto := by decide +kernel

/-- Contratación sin comprobación: la infracción depende de si la obra corresponde a la
propia actividad. -/
example : veredictoConforme { contrataObraOServicio := true, comprobacionRealizada := false } = .interpretativo := by decide +kernel

/-- La TGSS no libra la certificación: la infracción depende de los términos reglamentarios. -/
example : veredictoConforme { solicitudCertificacion := true, certificacionLibrada := false, diasDesdeSolicitud := 0 } = .interpretativo := by decide +kernel

/-- Obligaciones de Seguridad Social contraídas: la empresa principal responde. -/
example : veredictoEfecto "2.n1" { obligacionesSSContraidas := true, diasDesdeTerminacion := 0 } = .robusto := by decide +kernel

/-- Obligaciones salariales: la responsabilidad depende de si son «de naturaleza salarial». -/
example : veredictoEfecto "2.n3" { obligacionesSalarialesContraidas := true, diasDesdeTerminacion := 0 } = .interpretativo := by decide +kernel

/-- Actividad de vivienda: la exclusión bloquea la responsabilidad en toda lectura. -/
example : veredictoEfecto "2.n1" { obligacionesSSContraidas := true, diasDesdeTerminacion := 0, viviendaPropietario := true } = .contradictorio := by decide +kernel

/-- Trabajadores no informados: infracción en toda lectura. -/
example : veredictoConforme { trabajadoresContratista := true, trabajadoresInformados := false } = .contradictorio := by decide +kernel

/-- Toda la información debida: conforme. -/
example : veredictoConforme { trabajadoresContratista := true, trabajadoresInformados := true, informacionAntesDeInicio := true, informacionCompleta := true, informacionTGSSRealizada := true } = .robusto := by decide +kernel

/-- Falta la información a la TGSS: la infracción depende de los términos reglamentarios. -/
example : veredictoConforme { trabajadoresContratista := true, trabajadoresInformados := true, informacionAntesDeInicio := true, informacionCompleta := true, informacionTGSSRealizada := false } = .interpretativo := by decide +kernel

/-- No se informa de la razón social: infracción en toda lectura. -/
example : veredictoConforme { contratoConContratista := true, informaRazonSocial := false } = .contradictorio := by decide +kernel

/-- Falta el libro registro: la infracción depende de si se comparte «de forma continuada».
(Se satisface el resto de deberes de información para aislar 4.n2.) -/
example : veredictoConforme { contratoConContratista := true, informaRazonSocial := true, informaObjetoDuracion := true, informaLugar := true, informaNumeroTrabajadores := true, informaMedidasPrevencion := true, compartanCentroContinuado := true, disponeLibroRegistro := false, contratistaInformaRLT := true } = .interpretativo := by decide +kernel

/-- Toda la información y el libro a disposición: conforme. -/
example : veredictoConforme { contratoConContratista := true, informaRazonSocial := true, informaObjetoDuracion := true, informaLugar := true, informaNumeroTrabajadores := true, informaMedidasPrevencion := true, compartanCentroContinuado := true, disponeLibroRegistro := true, libroADispocion := true, contratistaInformaRLT := true } = .robusto := by decide +kernel

/-- La contratista no informa a la RLT: infracción en toda lectura. -/
example : veredictoConforme { contratoConContratista := true, contratistaInformaRLT := false } = .contradictorio := by decide +kernel

/-- La empresa y la contratista informan: conforme. -/
example : veredictoConforme { contratoConContratista := true, informaRazonSocial := true, informaObjetoDuracion := true, informaLugar := true, informaNumeroTrabajadores := true, informaMedidasPrevencion := true, contratistaInformaRLT := true } = .robusto := by decide +kernel

/-- Sin contrato, no hay obligación de informar. -/
example : veredictoConforme { contratoConContratista := false, contratistaInformaRLT := false } = .robusto := by decide +kernel

/-- Convenio propio: se aplica (efecto). -/
example : veredictoEfecto "6.n3" { convenioPropio := true } = .robusto := by decide +kernel

/-- Otro convenio sectorial: el efecto depende de si es aplicable conforme al título III. -/
example : veredictoEfecto "6.n2" { otroConvenioSectorial := true } = .interpretativo := by decide +kernel

/-- El convenio propio (efecto) y el convenio del sector (definición) aplican, pero no
generan infracción. -/
example : veredictoConforme { contratoConContratista := true, informaRazonSocial := true, informaObjetoDuracion := true, informaLugar := true, informaNumeroTrabajadores := true, informaMedidasPrevencion := true, contratistaInformaRLT := true, convenioPropio := true } = .robusto := by decide +kernel

/-- El derecho a formular cuestiones depende de si son «relativas a las condiciones de
ejecución». -/
example : veredictoAplica "7.n1" { trabajadoresContratista := true, trabajadoresSinRepresentacion := true, compartanCentroTrabajo := true } = .interpretativo := by decide +kernel

/-- La exclusión de reclamaciones propias produce efecto. -/
example : veredictoEfecto "7.n2" { reclamacionesPropiaEmpresa := true } = .robusto := by decide +kernel

/-- Con reclamaciones propias, el derecho no llega a aplicar en ninguna lectura. -/
example : veredictoAplica "7.n1" { trabajadoresContratista := true, trabajadoresSinRepresentacion := true, compartanCentroTrabajo := true, reclamacionesPropiaEmpresa := true } = .contradictorio := by decide +kernel

/-- La reunión depende de si comparten «de forma continuada». -/
example : veredictoAplica "8.n1" { compartanCentroContinuado := true } = .interpretativo := by decide +kernel

/-- Permiso y definicion nunca infringen. -/
example : veredictoConforme { compartanCentroContinuado := true, seReunen := true, disponeLibroRegistro := true, libroADispocion := true } = .robusto := by decide +kernel

/-- Sin centro continuado, el permiso no llega a aplicar. -/
example : veredictoAplica "8.n1" { compartanCentroContinuado := false } = .contradictorio := by decide +kernel

end ET.A42
