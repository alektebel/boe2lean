import LexBOE
/-!
# ET disposición adicional vigesimoséptima — Régimen jurídico aplicable en los casos de
contratas y subcontratas suscritas con centros especiales de empleo.

Modelado:
* Sin términos abiertos: `Lectura := Unit`.
* El efecto es la no aplicación del art. 42.6 ET.
-/

namespace ET.Da_6
open LexBOE

/-- Hechos de una situación de contrata o subcontrata con centro especial de empleo. -/
structure Caso where
  /-- La relación es una contrata o subcontrata. -/
  contrataOSubcontrata : Bool := false
  /-- La contratista/subcontratista es un centro especial de empleo regulado en el
  RDLGS 1/2013. -/
  conCentroEspecialDeEmpleo : Bool := false
  deriving Repr

abbrev Lectura := Unit

-- ref: ET art. 42.6; ref: RDLGS 1/2013, de 29 de noviembre (Ley General de derechos de
-- las personas con discapacidad).
def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .efecto,
    texto := "no será de aplicación el artículo 42.6 del texto refundido de la Ley del Estatuto de los Trabajadores",
    supuesto := fun s => s.contrataOSubcontrata && s.conCentroEspecialDeEmpleo,
    conducta := fun _ => true }
]

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Contrata o subcontrata con centro especial de empleo: se produce el efecto de no
aplicación del art. 42.6. -/
example : veredictoEfecto "0.n1"
    { contrataOSubcontrata := true, conCentroEspecialDeEmpleo := true } = .robusto := by decide +kernel

/-- Sin contrata o subcontrata: el efecto no se produce. -/
example : veredictoEfecto "0.n1"
    { contrataOSubcontrata := false, conCentroEspecialDeEmpleo := true } = .contradictorio := by decide +kernel

/-- Contrata con empresa que no es centro especial de empleo: el efecto no se produce. -/
example : veredictoEfecto "0.n1"
    { contrataOSubcontrata := true, conCentroEspecialDeEmpleo := false } = .contradictorio := by decide +kernel

end ET.Da_6
