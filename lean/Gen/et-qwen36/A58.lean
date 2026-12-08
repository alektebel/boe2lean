import LexBOE
/-!
# ET art. 58 — Faltas y sanciones de los trabajadores

Modelado:
* No hay duraciones ni cuantías en este artículo; los hechos son cualificados.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las remisiones a «disposiciones legales o convenio colectivo» no se formalizan
  (ref: ET art. 58.1); se cuantifican mediante `Lectura`.
-/

namespace ET.A58
open LexBOE

/-- Hechos de una situación de faltas y sanciones. -/
structure Caso where
  /-- 58.1: el incumplimiento laboral que motiva la sanción. -/
  incumplimientoLaboral : Bool := false
  /-- 58.1: la dirección ha impuesto sanción al trabajador. -/
  sancionImpuesta : Bool := false
  -- 58.2
  /-- La sanción es revisable ante la jurisdicción social. -/
  revisableAnteJurisdiccionSocial : Bool := false
  /-- Existe comunicación escrita al trabajador. -/
  comunicacionEscrita : Bool := false
  /-- La comunicación hace constar la fecha y los hechos que la motivan. -/
  constaFechaYHechos : Bool := false
  -- 58.3
  /-- La sanción reduce la duración de las vacaciones. -/
  reduccionVacaciones : Bool := false
  /-- La sanción minora otros derechos al descanso. -/
  minoracionDerechosDescanso : Bool := false
  /-- La sanción es multa de haber. -/
  multaDeHaber : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- 58.1 «de acuerdo con la graduación de faltas y sanciones que se establezcan en las
  disposiciones legales o en el convenio colectivo que sea aplicable»: ¿la sanción impuesta
  se ajusta a la graduación aplicable? -/
  graduacionRespetada : Bool
  /-- 58.2 «La sanción de las faltas graves y muy graves»: ¿la falta sancionada es grave
  o muy grave? -/
  faltaGraveOMuyGrave : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- 58.1
  { id := "1.n1", modalidad := .permiso, destinatario := "la dirección de las empresas",
    texto := "Los trabajadores podrán ser sancionados por la dirección de las empresas en virtud de incumplimientos laborales",
    supuesto := fun s => s.incumplimientoLaboral, conducta := fun s => s.sancionImpuesta },
  -- El «de acuerdo con la graduación …» se toma como obligación de la dirección; el término
  -- abierto (qué graduación rige) se lee de `L`. -- ref: disposiciones legales / convenio colectivo
  { id := "1.n2", modalidad := .obligacion, destinatario := "la dirección de las empresas",
    texto := "de acuerdo con la graduación de faltas y sanciones que se establezcan en las disposiciones legales o en el convenio colectivo que sea aplicable",
    supuesto := fun s => s.sancionImpuesta && s.incumplimientoLaboral,
    conducta := fun _ => L.graduacionRespetada },
  -- 58.2
  { id := "2.n1", modalidad := .derecho, destinatario := "la persona trabajadora",
    texto := "La valoración de las faltas y las correspondientes sanciones impuestas por la dirección de la empresa serán siempre revisables ante la jurisdicción social",
    supuesto := fun s => s.sancionImpuesta, conducta := fun s => s.revisableAnteJurisdiccionSocial },
  { id := "2.n2", modalidad := .obligacion, destinatario := "la dirección de la empresa",
    texto := "requerirá comunicación escrita al trabajador",
    supuesto := fun s => s.sancionImpuesta && L.faltaGraveOMuyGrave,
    conducta := fun s => s.comunicacionEscrita },
  { id := "2.n3", modalidad := .obligacion, destinatario := "la dirección de la empresa",
    texto := "haciendo constar la fecha y los hechos que la motivan",
    supuesto := fun s => s.sancionImpuesta && L.faltaGraveOMuyGrave,
    conducta := fun s => s.constaFechaYHechos },
  -- 58.3
  { id := "3.n1", modalidad := .prohibicion, destinatario := "la dirección de las empresas",
    texto := "No se podrán imponer sanciones que consistan en la reducción de la duración de las vacaciones",
    supuesto := fun s => s.sancionImpuesta, conducta := fun s => s.reduccionVacaciones },
  { id := "3.n2", modalidad := .prohibicion, destinatario := "la dirección de las empresas",
    texto := "u otra minoración de los derechos al descanso del trabajador",
    supuesto := fun s => s.sancionImpuesta, conducta := fun s => s.minoracionDerechosDescanso },
  { id := "3.n3", modalidad := .prohibicion, destinatario := "la dirección de las empresas",
    texto := "o multa de haber",
    supuesto := fun s => s.sancionImpuesta, conducta := fun s => s.multaDeHaber }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoInfraccion (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

/-- 58.1: hay incumplimiento pero no se impone sanción: conforme en toda lectura. -/
example : veredictoConforme { incumplimientoLaboral := true } = .robusto := by decide +kernel

/-- 58.1: sanción impuesta y el resto conforme; sólo depende de si se respeta la
graduación aplicable. -/
example : veredictoConforme
    { incumplimientoLaboral := true, sancionImpuesta := true,
      revisableAnteJurisdiccionSocial := true, comunicacionEscrita := true,
      constaFechaYHechos := true } = .interpretativo := by decide +kernel

/-- 58.1: la infracción de 1.n2 depende de la lectura de la graduación aplicable. -/
example : veredictoInfraccion "1.n2"
    { incumplimientoLaboral := true, sancionImpuesta := true } = .interpretativo := by decide +kernel

/-- 58.1: la dirección sanciona, pero con multa de haber: 58.3 lo prohíbe en toda lectura;
la autorización de 58.1 no la ampara. -/
example : veredictoConforme
    { incumplimientoLaboral := true, sancionImpuesta := true,
      revisableAnteJurisdiccionSocial := true, comunicacionEscrita := true,
      constaFechaYHechos := true, multaDeHaber := true } = .contradictorio := by decide +kernel

/-- 58.2: sanción revisable y con comunicación completa: conforme en toda lectura
(1.n2 no aplica al no haber incumplimiento). -/
example : veredictoConforme
    { sancionImpuesta := true, revisableAnteJurisdiccionSocial := true,
      comunicacionEscrita := true, constaFechaYHechos := true } = .robusto := by decide +kernel

/-- 58.2: sanción impuesta y no revisable: 2.n1 se infringe en toda lectura. -/
example : veredictoConforme { sancionImpuesta := true } = .contradictorio := by decide +kernel

/-- 58.2: falta sin comunicación escrita; sólo se infringe 2.n2 si la falta es
«grave o muy grave». -/
example : veredictoConforme
    { sancionImpuesta := true, revisableAnteJurisdiccionSocial := true,
      comunicacionEscrita := false, constaFechaYHechos := true } = .interpretativo := by decide +kernel

/-- 58.2: falta sin que consten fecha y hechos; depende de la lectura de «grave». -/
example : veredictoInfraccion "2.n3"
    { sancionImpuesta := true, comunicacionEscrita := true, constaFechaYHechos := false }
    = .interpretativo := by decide +kernel

/-- 58.3: sanción que reduce vacaciones: prohibida en toda lectura. -/
example : veredictoConforme
    { sancionImpuesta := true, reduccionVacaciones := true,
      revisableAnteJurisdiccionSocial := true, comunicacionEscrita := true,
      constaFechaYHechos := true } = .contradictorio := by decide +kernel

/-- 58.3: multa de haber: prohibida en toda lectura. -/
example : veredictoInfraccion "3.n3"
    { sancionImpuesta := true, multaDeHaber := true } = .robusto := by decide +kernel

/-- 58.3: sin sanción impuesta, la prohibición no se activa aunque conste la reducción. -/
example : veredictoConforme { sancionImpuesta := false, reduccionVacaciones := true } = .robusto := by decide +kernel

end ET.A58
