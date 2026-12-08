import LexBOE
/-!
# ET disposición adicional primera — Trabajo por cuenta propia

Modelado:
* El texto no contiene términos abiertos: la excepción remite a un «precepto legal»
  que debe «disponer expresamente», condición que se toma como hecho del `Caso`.
* La regla general se modela como prohibición de someter el trabajo por cuenta propia
  a la legislación laboral; la excepción, como efecto que produce el sometimiento
  cuando existe precepto legal expreso.
* Aproximación del formalizador: el texto limita la excepción a «aquellos aspectos»;
  el modelo la trata como bloque general de la prohibición si concurre precepto expreso.
-- ref: legislación laboral; preceptos legales (no formalizados)
-/

namespace ET.Daprimera
open LexBOE

/-- Hechos de una situación de trabajo por cuenta propia. -/
structure Caso where
  /-- El trabajo se realiza por cuenta propia. -/
  trabajoCuentaPropia : Bool := true
  /-- El trabajo está (en la situación) sometido a la legislación laboral. -/
  sometidoALegislacionLaboral : Bool := false
  /-- Existe un precepto legal que dispone expresamente el sometimiento del aspecto. -/
  preceptoLegalExpreso : Bool := false
  deriving Repr

/-- El texto carece de términos abiertos: no hay lecturas que cuantificar. -/
abbrev Lectura := Unit

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .prohibicion,
    texto := "El trabajo realizado por cuenta propia no estará sometido a la legislación laboral",
    supuesto := fun s => s.trabajoCuentaPropia,
    conducta := fun s => s.sometidoALegislacionLaboral },
  { id := "n2", modalidad := .efecto, excepcionDe := ["n1"],
    texto := "excepto en aquellos aspectos que por precepto legal se disponga expresamente",
    supuesto := fun s => s.trabajoCuentaPropia && s.preceptoLegalExpreso,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Trabajo por cuenta propia sometido a la legislación laboral sin precepto expreso:
infringe la prohibición en toda lectura. -/
example : veredictoConforme
    { trabajoCuentaPropia := true, sometidoALegislacionLaboral := true,
      preceptoLegalExpreso := false } = .contradictorio := by decide +kernel

/-- …y conforme cuando existe precepto legal expreso que excepciona la prohibición. -/
example : veredictoConforme
    { trabajoCuentaPropia := true, sometidoALegislacionLaboral := true,
      preceptoLegalExpreso := true } = .robusto := by decide +kernel

/-- El precepto expreso produce el efecto de sometimiento (n2). -/
example : veredictoEfecto "n2"
    { trabajoCuentaPropia := true, preceptoLegalExpreso := true } = .robusto := by decide +kernel

/-- Sin precepto expreso no se produce el efecto n2. -/
example : veredictoEfecto "n2"
    { trabajoCuentaPropia := true, preceptoLegalExpreso := false } = .contradictorio := by decide +kernel

/-- Trabajo no realizado por cuenta propia: la prohibición no alcanza. -/
example : veredictoConforme
    { trabajoCuentaPropia := false, sometidoALegislacionLaboral := true } = .robusto := by decide +kernel

end ET.Daprimera
