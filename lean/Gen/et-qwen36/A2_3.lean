import LexBOE
/-!
# ET art. 21 bis — Transición a otra forma de empleo

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Términos abiertos cuantificados en `Lectura`:
  - «condiciones de mayor previsibilidad, duración o estabilidad en el empleo» (a1.d);
  - «de manera motivada» (a2).
* «procedimientos específicos» (a4) no se trata como término abierto: es un descriptor
  determinista (procedimientos propios de este artículo), no un estándar vago o discrecional.
* Las referencias a «apartado 1»/«apartados anteriores» son internas al artículo; los
  convenios colectivos y acuerdos de empresa son lex specialis no formalizados.
-/

namespace ET.A2_3
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de transición a otra forma de empleo. -/
structure Caso where
  -- a21 bis.1
  puestoVacante : Bool := true
  solicitudPresentada : Bool := false
  conversionTiempo : Bool := false            -- a) completo↔parcial o incremento horas parcial
  conversionIndefinido : Bool := false        -- b) temporal/formativo → indefinido
  conversionFijoDiscontinuo : Bool := false   -- c) fijo-discontinuo → ordinario indefinido
  otroSupuesto : Bool := false                -- d) cualquier otro supuesto
  antiguedad : Nat := 0                       -- días en la empresa
  -- a21 bis.2
  respuestaDada : Bool := false
  respuestaPorEscrito : Bool := false
  diasRespuesta : Nat := 0
  plantilla : Nat := 100                      -- personas trabajadoras de la empresa
  -- a21 bis.3
  informacionTrabajadores : Bool := false
  informacionRepresentacion : Bool := false
  medioAseguraRecepcion : Bool := false
  -- a21 bis.4
  hayConvenioColectivo : Bool := false
  hayAcuerdoEmpresa : Bool := false
  procedimientoEstablecido : Bool := false
  procedimientoRespetaLimites : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a21 bis.1.d «condiciones de mayor previsibilidad, duración o estabilidad en el empleo»:
  ¿el cambio de contrato o puesto permite acceder a esas condiciones? -/
  mejoraCondiciones : Bool
  /-- a21 bis.2 «de manera motivada»: ¿la respuesta está motivada? -/
  respuestaMotivada : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

/-- ¿La solicitud encaja en alguno de los casos del apartado 1? -/
def solicitudReferida (s : Caso) (L : Lectura) : Bool :=
  s.puestoVacante && (s.conversionTiempo || s.conversionIndefinido || s.conversionFijoDiscontinuo ||
    (s.otroSupuesto && L.mejoraCondiciones && s.antiguedad ≥ 6 * mes))

/-- Convenio colectivo o, en su defecto (sin convenio), acuerdo de empresa. -/
def hayInstrumento (s : Caso) : Bool :=
  s.hayConvenioColectivo || (!s.hayConvenioColectivo && s.hayAcuerdoEmpresa)

def normas (L : Lectura) : Normas Caso := [
  -- a21 bis.1: permiso de solicitar la transición a puestos vacantes.
  { id := "1.n1", modalidad := .permiso, destinatario := "Las personas trabajadoras",
    texto := "podrán solicitar a su empresa la transición a puestos de trabajo vacantes",
    supuesto := fun s => s.puestoVacante && s.conversionTiempo,
    conducta := fun s => s.solicitudPresentada },
  { id := "1.n2", modalidad := .permiso, destinatario := "Las personas trabajadoras",
    texto := "podrán solicitar a su empresa la transición a puestos de trabajo vacantes",
    supuesto := fun s => s.puestoVacante && s.conversionIndefinido,
    conducta := fun s => s.solicitudPresentada },
  { id := "1.n3", modalidad := .permiso, destinatario := "Las personas trabajadoras",
    texto := "podrán solicitar a su empresa la transición a puestos de trabajo vacantes",
    supuesto := fun s => s.puestoVacante && s.conversionFijoDiscontinuo,
    conducta := fun s => s.solicitudPresentada },
  { id := "1.n4", modalidad := .permiso, destinatario := "Las personas trabajadoras",
    texto := "En cualquier otro supuesto en el que el cambio de contrato o de puesto de trabajo permita acceder a condiciones de mayor previsibilidad, duración o estabilidad en el empleo, siempre que la persona trabajadora cuente con una antigüedad mínima de seis meses en la empresa.",
    supuesto := fun s => s.puestoVacante && s.otroSupuesto && L.mejoraCondiciones && s.antiguedad ≥ 6 * mes,
    conducta := fun s => s.solicitudPresentada },
  -- a21 bis.2: obligación de respuesta motivada y por escrito.
  { id := "2.n1", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa deberá tomar en consideración y dar respuesta a cualquiera de las solicitudes referidas en el apartado anterior de manera motivada y por escrito",
    supuesto := fun s => s.solicitudPresentada && solicitudReferida s L,
    conducta := fun s => s.respuestaDada && s.respuestaPorEscrito && L.respuestaMotivada },
  -- Plazo máximo general: un mes (plantillas que superan las diez personas).
  { id := "2.n2", modalidad := .obligacion, destinatario := "La empresa",
    texto := "en el plazo establecido máximo de un mes con carácter general",
    supuesto := fun s => s.solicitudPresentada && solicitudReferida s L && s.plantilla > 10,
    conducta := fun s => s.respuestaDada && s.diasRespuesta ≤ mes },
  -- Plazo máximo para pequeñas empresas: tres meses (plantillas que no superan las diez).
  { id := "2.n3", modalidad := .obligacion, destinatario := "La empresa",
    texto := "o de tres meses en el caso de empresas cuyas plantillas no superen las diez personas trabajadoras",
    supuesto := fun s => s.solicitudPresentada && solicitudReferida s L && s.plantilla ≤ 10,
    conducta := fun s => s.respuestaDada && s.diasRespuesta ≤ 3 * mes },
  -- a21 bis.3: obligación de información.
  { id := "3.n1", modalidad := .obligacion, destinatario := "La empresa",
    texto := "La empresa deberá informar a las personas trabajadoras y a su representación legal de los puestos de trabajo vacantes previstos en el apartado 1, mediante cualquier medio que asegure la recepción de la información.",
    supuesto := fun s => s.puestoVacante,
    conducta := fun s => s.informacionTrabajadores && s.informacionRepresentacion && s.medioAseguraRecepcion },
  -- a21 bis.4: procedimiento de convenio/acuerdo y su límite de respeto a los apartados anteriores.
  { id := "4.n1", modalidad := .permiso,
    destinatario := "Los convenios colectivos o, en su defecto, los acuerdos de empresa",
    texto := "Los convenios colectivos o, en su defecto, los acuerdos de empresa podrán establecer procedimientos específicos para la presentación de las solicitudes de conversión y la facilitación de la información previstas en este artículo",
    supuesto := fun s => hayInstrumento s,
    conducta := fun s => s.procedimientoEstablecido },
  { id := "4.n2", modalidad := .obligacion,
    destinatario := "Los convenios colectivos o, en su defecto, los acuerdos de empresa",
    texto := "que deberán respetar, en todo caso, los límites establecidos en los apartados anteriores.",
    supuesto := fun s => s.procedimientoEstablecido && hayInstrumento s,
    conducta := fun s => s.procedimientoRespetaLimites }
]

/-! ## Veredictos -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => let ns := normas L; ns.any fun n => n.id == id && aplica ns n s

/-- Caso con solicitud válida (conversión de tiempo) y respuesta dada por escrito;
la información del apartado 3 queda cumplida para aislar los demás apartados. -/
def casoConRespuesta (plantilla dias : Nat) : Caso :=
  { puestoVacante := true, informacionTrabajadores := true,
    informacionRepresentacion := true, medioAseguraRecepcion := true,
    conversionTiempo := true, solicitudPresentada := true, plantilla := plantilla,
    respuestaDada := true, respuestaPorEscrito := true, diasRespuesta := dias }

/-! ## Casos de prueba -/

/-- a) Conversión de tiempo completo a parcial con puesto vacante: el permiso aplica en toda lectura. -/
example : veredictoAplica "1.n1" { puestoVacante := true, conversionTiempo := true } = .robusto := by decide +kernel

/-- b) Conversión a indefinido: el permiso aplica en toda lectura. -/
example : veredictoAplica "1.n2" { puestoVacante := true, conversionIndefinido := true } = .robusto := by decide +kernel

/-- d) Otro supuesto con seis meses de antigüedad: depende de si el cambio da «mayor previsibilidad…». -/
example : veredictoAplica "1.n4" { puestoVacante := true, otroSupuesto := true, antiguedad := 6 * mes } = .interpretativo := by decide +kernel

/-- d) Sin la antigüedad mínima de seis meses: el permiso nunca aplica. -/
example : veredictoAplica "1.n4" { puestoVacante := true, otroSupuesto := true, antiguedad := 0 } = .contradictorio := by decide +kernel

/-- Solicitud válida sin respuesta de la empresa: infracción en toda lectura. -/
example : veredictoConforme
    { puestoVacante := true, informacionTrabajadores := true,
      informacionRepresentacion := true, medioAseguraRecepcion := true,
      conversionTiempo := true, solicitudPresentada := true, plantilla := 100 }
    = .contradictorio := by decide +kernel

/-- Respuesta escrita dentro del mes, pero la motivación se cuantifica: veredicto interpretativo. -/
example : veredictoConforme (casoConRespuesta 100 30) = .interpretativo := by decide +kernel

/-- Respuesta a los 60 días en empresa de más de diez: se excede el plazo general, siempre infracción. -/
example : veredictoConforme (casoConRespuesta 100 60) = .contradictorio := by decide +kernel

/-- Empresa de diez personas, respuesta a los 60 días (dentro de los tres meses): sólo depende de la motivación. -/
example : veredictoConforme (casoConRespuesta 10 60) = .interpretativo := by decide +kernel

/-- Puesto vacante sin informar: infracción del apartado 3 en toda lectura. -/
example : veredictoConforme { puestoVacante := true } = .contradictorio := by decide +kernel

/-- Puesto vacante informado a trabajadores, representación y por medio seguro: conforme. -/
example : veredictoConforme
    { puestoVacante := true, informacionTrabajadores := true,
      informacionRepresentacion := true, medioAseguraRecepcion := true }
    = .robusto := by decide +kernel

/-- Información a trabajadores pero no a la representación legal: infracción. -/
example : veredictoConforme
    { puestoVacante := true, informacionTrabajadores := true,
      informacionRepresentacion := false, medioAseguraRecepcion := true }
    = .contradictorio := by decide +kernel

/-- Convenio colectivo con procedimiento que respeta los límites: conforme. -/
example : veredictoConforme
    { puestoVacante := false, hayConvenioColectivo := true,
      procedimientoEstablecido := true, procedimientoRespetaLimites := true }
    = .robusto := by decide +kernel

/-- Acuerdo de empresa (sin convenio) con procedimiento que no respeta los límites: infracción. -/
example : veredictoConforme
    { puestoVacante := false, hayAcuerdoEmpresa := true,
      procedimientoEstablecido := true, procedimientoRespetaLimites := false }
    = .contradictorio := by decide +kernel

/-- Sin convenio ni acuerdo de empresa, el permiso del apartado 4 no llega a aplicarse. -/
example : veredictoAplica "4.n1" { puestoVacante := false } = .contradictorio := by decide +kernel

/-- Con convenio colectivo, el permiso del apartado 4 aplica en toda lectura. -/
example : veredictoAplica "4.n1" { hayConvenioColectivo := true } = .robusto := by decide +kernel

end ET.A2_3
