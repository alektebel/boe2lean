import LexBOE
/-!
# ET disposición adicional séptima — Regulación de condiciones por rama de actividad

Modelado:
* La disposición abre una facultad (permiso) al Gobierno para regular condiciones de
  trabajo por rama de actividad cuando no exista convenio colectivo, a propuesta del
  Ministerio y previas las consultas que considere oportunas.
* Se reserva la prioridad del procedimiento del artículo 92 ET (cuyo contenido no se
  formaliza: es referencia a otro artículo).
* «que considere oportunas» es un término abierto (discrecional): se cuantifica sobre él.
-/

namespace ET.Daseptima
open LexBOE

/-- Hechos de una situación de regulación de condiciones por rama de actividad. -/
structure Caso where
  /-- ¿Existe convenio colectivo en el sector económico o demarcación territorial? -/
  existeConvenioColectivo : Bool := false
  /-- ¿Se realiza la regulación de condiciones por rama de actividad? -/
  regulacionPorRamaRealizada : Bool := false
  /-- ¿Se hace a propuesta del Ministerio de Empleo y Seguridad Social? -/
  propuestaMinisterio : Bool := false
  /-- ¿Se han realizado las consultas previas? -/
  consultasRealizadas : Bool := false
  /-- ¿El procedimiento del artículo 92 es prioritario? -/
  procedimiento92Prioritario : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «previas las consultas que considere oportunas»: ¿las consultas realizadas son
  las que el Gobierno considere oportunas? -/
  consultasOportunas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .permiso, destinatario := "el Gobierno",
    texto := "podrá realizarse por el Gobierno, a propuesta del Ministerio de Empleo y Seguridad Social, previas las consultas que considere oportunas a las asociaciones empresariales y organizaciones sindicales",
    supuesto := fun s => !s.existeConvenioColectivo && s.propuestaMinisterio && s.consultasRealizadas && L.consultasOportunas,
    conducta := fun s => s.regulacionPorRamaRealizada },
  -- ref: ET art. 92 (el contenido de dicho artículo no se formaliza)
  { id := "n2", modalidad := .efecto,
    texto := "sin perjuicio de lo dispuesto en el artículo 92, que será siempre procedimiento prioritario",
    supuesto := fun _ => true, conducta := fun s => s.procedimiento92Prioritario }
]

/-! ## Casos de prueba -/

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Sin convenio, con propuesta y consultas realizadas: que la facultad llegue a aplicarse
depende de si las consultas son las «que el Gobierno considere oportunas». -/
example : veredictoAplica "n1" { propuestaMinisterio := true, consultasRealizadas := true }
    = .interpretativo := by decide +kernel

/-- Sin consultas previas: la facultad no aplica en ninguna lectura. -/
example : veredictoAplica "n1" { propuestaMinisterio := true, consultasRealizadas := false }
    = .contradictorio := by decide +kernel

/-- Con convenio colectivo: el supuesto de la facultad queda excluido en toda lectura. -/
example : veredictoAplica "n1"
    { existeConvenioColectivo := true, propuestaMinisterio := true, consultasRealizadas := true }
    = .contradictorio := by decide +kernel

/-- El procedimiento del artículo 92 es siempre prioritario: efecto producido en toda lectura. -/
example : veredictoEfecto "n2" { } = .robusto := by decide +kernel

end ET.Daseptima
