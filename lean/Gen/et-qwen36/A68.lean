import LexBOE
/-!
# ET art. 68 — Garantías de los representantes de los trabajadores

Modelado:
* Las garantías se modelan como normas con sus supuestos y conductas.
* Los términos abiertos («faltas graves o muy graves», «interés laboral o social»,
  «a salvo de lo que se disponga en los convenios colectivos») son bits de `Lectura`;
  los veredictos cuantifican sobre ellos.
* La escala de crédito de horas se calcula según el número de trabajadores del centro.
* El artículo no contiene nulidades ni efectos, por lo que solo se usa `veredictoConforme`.
-/

namespace ET.A68
open LexBOE

/-- Hechos de una situación de garantías sindicales. -/
structure Caso where
  esRepresentante : Bool := true
  -- a) expediente contradictorio
  sancionPorFalta : Bool := false
  expedienteAbierto : Bool := false
  comiteOido : Bool := false
  -- b) prioridad de permanencia
  suspensionOExtincion : Bool := false
  causasTecnologicasOEconomicas : Bool := false
  prioridadPermanencia : Bool := false
  -- c) protección contra despido/sanción
  enEjercicioFunciones : Bool := false
  anoSiguienteMandato : Bool := false
  despidoOSancion : Bool := false
  revocacionODimision : Bool := false
  basadoEnAccionRepresentacion : Bool := false
  discriminacionPromocion : Bool := false
  -- d) libertad de expresión y publicaciones
  empresaImpideOpiniones : Bool := false
  publicacionDistribuida : Bool := false
  perturbaTrabajo : Bool := false
  comunicadoEmpresa : Bool := false
  -- e) crédito de horas
  numTrabajadores : Nat := 0
  horasAsignadas : Nat := 15
  numMiembros : Nat := 1
  horasAcumuladas : Nat := 0
  convenioAcumula : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «a salvo de lo que se disponga en los convenios colectivos»: ¿el convenio colectivo
  modifica las garantías? -/
  convenioModifica : Bool
  /-- «faltas graves o muy graves»: ¿la falta es grave o muy grave? -/
  faltaGrave : Bool
  /-- «interés laboral o social»: ¿la publicación es de interés laboral o social? -/
  interesLaboralOSocial : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

/-- Escala de crédito de horas mensuales según el número de trabajadores del centro. -/
def escalaHoras (s : Caso) : Nat :=
  if s.numTrabajadores ≤ 100 then 15
  else if s.numTrabajadores ≤ 250 then 20
  else if s.numTrabajadores ≤ 500 then 30
  else if s.numTrabajadores ≤ 750 then 35
  else 40

def normas (L : Lectura) : Normas Caso := [
  -- Intro: derecho a garantías (marco general; el convenio colectivo puede modularlo)
  { id := "n1", modalidad := .derecho,
    destinatario := "Los miembros del comité de empresa y los delegados de personal",
    texto := "tendrán, a salvo de lo que se disponga en los convenios colectivos, las siguientes garantías",
    supuesto := fun s => s.esRepresentante && !L.convenioModifica,
    conducta := fun _ => true },
  -- a) expediente contradictorio: apertura
  { id := "n2", modalidad := .obligacion,
    texto := "Apertura de expediente contradictorio en el supuesto de sanciones por faltas graves o muy graves",
    supuesto := fun s => s.sancionPorFalta && L.faltaGrave,
    conducta := fun s => s.expedienteAbierto },
  -- a) expediente contradictorio: audiencia del comité o restantes delegados
  { id := "n3", modalidad := .obligacion,
    destinatario := "el comité de empresa o restantes delegados de personal",
    texto := "en el que serán oídos, aparte del interesado, el comité de empresa o restantes delegados de personal",
    supuesto := fun s => s.sancionPorFalta && L.faltaGrave,
    conducta := fun s => s.comiteOido },
  -- b) prioridad de permanencia
  { id := "n4", modalidad := .derecho,
    texto := "Prioridad de permanencia en la empresa o centro de trabajo respecto de los demás trabajadores, en los supuestos de suspensión o extinción por causas tecnológicas o económicas",
    supuesto := fun s => s.suspensionOExtincion && s.causasTecnologicasOEconomicas,
    conducta := fun s => s.prioridadPermanencia },
  -- c) no ser despedido ni sancionado durante el mandato y el año siguiente
  { id := "n5", modalidad := .prohibicion,
    texto := "No ser despedido ni sancionado durante el ejercicio de sus funciones ni dentro del año siguiente a la expiración de su mandato",
    supuesto := fun s => s.esRepresentante && (s.enEjercicioFunciones || s.anoSiguienteMandato),
    conducta := fun s => s.despidoOSancion },
  -- c) excepción: revocación o dimisión cuando el despido se basa en la acción de representación
  { id := "n6", modalidad := .permiso, excepcionDe := ["n5"],
    texto := "salvo en caso de que esta se produzca por revocación o dimisión, siempre que el despido o sanción se base en la acción del trabajador en el ejercicio de su representación",
    supuesto := fun s => s.revocacionODimision && s.basadoEnAccionRepresentacion,
    conducta := fun s => s.despidoOSancion },
  -- c) no discriminación en promoción económica o profesional
  { id := "n7", modalidad := .prohibicion,
    texto := "no podrá ser discriminado en su promoción económica o profesional en razón, precisamente, del desempeño de su representación",
    supuesto := fun s => s.esRepresentante,
    conducta := fun s => s.discriminacionPromocion },
  -- d) expresar opiniones con libertad
  { id := "n8", modalidad := .derecho,
    texto := "Expresar, colegiadamente si se trata del comité, con libertad sus opiniones en las materias concernientes a la esfera de su representación",
    supuesto := fun s => s.esRepresentante,
    conducta := fun s => !s.empresaImpideOpiniones },
  -- d) publicar y distribuir publicaciones de interés laboral o social
  { id := "n9", modalidad := .permiso,
    texto := "pudiendo publicar y distribuir, sin perturbar el normal desenvolvimiento del trabajo, las publicaciones de interés laboral o social, comunicándolo a la empresa",
    supuesto := fun s => s.esRepresentante && L.interesLaboralOSocial && !s.perturbaTrabajo && s.comunicadoEmpresa,
    conducta := fun s => s.publicacionDistribuida },
  -- e) crédito de horas mensuales retribuidas según escala
  { id := "n10", modalidad := .derecho,
    texto := "Disponer de un crédito de horas mensuales retribuidas cada uno de los miembros del comité o delegado de personal en cada centro de trabajo, para el ejercicio de sus funciones de representación, de acuerdo con la siguiente escala",
    supuesto := fun s => s.esRepresentante,
    conducta := fun s => s.horasAsignadas == escalaHoras s },
  -- e) acumulación de horas pactada en convenio colectivo
  { id := "n11", modalidad := .permiso,
    texto := "Podrá pactarse en convenio colectivo la acumulación de horas de los distintos miembros del comité de empresa y, en su caso, de los delegados de personal, en uno o varios de sus componentes, sin rebasar el máximo total, pudiendo quedar relevado o relevados del trabajo, sin perjuicio de su remuneración",
    supuesto := fun s => s.convenioAcumula,
    conducta := fun s => s.horasAcumuladas ≤ s.numMiembros * escalaHoras s }
]
-- ref: ET art. 54 (la excepción de n5 no prejudica lo establecido en el art. 54)

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Representante con crédito de horas correcto (15 h para ≤ 100 trabajadores) y sin
ninguna otra situación activadora: conforme en toda lectura. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- Sanción por falta sin abrir expediente: la infracción de n2/n3 depende de si la falta
es «grave o muy grave» (término abierto). -/
example : veredictoConforme { sancionPorFalta := true } = .interpretativo := by decide +kernel

/-- Despido durante el ejercicio de funciones sin excepción aplicable: n5 se infringe
en toda lectura. -/
example : veredictoConforme { enEjercicioFunciones := true, despidoOSancion := true }
    = .contradictorio := by decide +kernel

/-- Despido durante el ejercicio con revocación del mandato y basado en la acción de
representación: la excepción n6 bloquea n5, conforme. -/
example : veredictoConforme
    { enEjercicioFunciones := true, despidoOSancion := true,
      revocacionODimision := true, basadoEnAccionRepresentacion := true }
    = .robusto := by decide +kernel

/-- Discriminación en promoción económica: n7 se infringe en toda lectura. -/
example : veredictoConforme { discriminacionPromocion := true }
    = .contradictorio := by decide +kernel

/-- La empresa impide expresar opiniones: n8 (derecho) se infringe en toda lectura. -/
example : veredictoConforme { empresaImpideOpiniones := true }
    = .contradictorio := by decide +kernel

/-- Crédito de horas incorrecto (20 h en vez de 15 h para ≤ 100 trabajadores): n10 se
infringe en toda lectura. -/
example : veredictoConforme { numTrabajadores := 100, horasAsignadas := 20 }
    = .contradictorio := by decide +kernel

/-- Crédito de horas correcto (15 h para 100 trabajadores): conforme. -/
example : veredictoConforme { numTrabajadores := 100, horasAsignadas := 15 }
    = .robusto := by decide +kernel

/-- Publicación distribuida sin comunicar a la empresa: n9 es un permiso, no se infringe;
conforme en toda lectura. -/
example : veredictoConforme { publicacionDistribuida := true }
    = .robusto := by decide +kernel

/-- Suspensión por causas tecnológicas sin otorgar prioridad de permanencia: n4 se
infringe en toda lectura. -/
example : veredictoConforme
    { suspensionOExtincion := true, causasTecnologicasOEconomicas := true }
    = .contradictorio := by decide +kernel

end ET.A68
