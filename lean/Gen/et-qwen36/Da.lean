import LexBOE
/-!
# ET — Disposición adicional vigesimosegunda.
Permisos de nacimiento, adopción, del progenitor diferente de la madre biológica
y lactancia del personal laboral al servicio de las Administraciones públicas.

Modelado:
* El artículo no contiene reglas sustantivas propias: (i) hace «de aplicación» los
  permisos del TREBEP y (ii) excluye las suspensiones del ET para este personal.
  Ambas son consecuencias jurídicas automáticas, de ahí la modalidad `efecto`.
* El único término abierto del texto es «en su caso»; se cuantifica sobre él y nunca
  se resuelve dentro de una norma.
* No hay duraciones ni cuantías en el artículo, así que `Caso` sólo lleva `Bool`.
-/

namespace ET.Da
open LexBOE

/-- Hechos de una situación de permiso para personal laboral al servicio de las
Administraciones públicas. -/
structure Caso where
  /-- ¿El sujeto es personal laboral de las Administraciones públicas? -/
  personalLaboralAAPP : Bool := true
  /-- Supuestos de hecho listados en el artículo. -/
  nacimiento : Bool := false
  adopcion : Bool := false
  progenitorDiferenteMadreBiologica : Bool := false
  lactancia : Bool := false
  /-- ¿Se aplica al hecho el permiso regulado en el TREBEP? -/
  permisoTREBEP : Bool := false
  /-- ¿Corresponderían por el mismo hecho las suspensiones de contratos de trabajo del ET? -/
  suspensionETCorresponderia : Bool := false
  deriving Repr

/-- ¿Concurre alguno de los cuatro supuestos de hecho del artículo? -/
def hechoProtegido (s : Caso) : Bool :=
  s.nacimiento || s.adopcion || s.progenitorDiferenteMadreBiologica || s.lactancia

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «que, en su caso, corresponderían por los mismos supuestos de hecho»: ¿la no
  aplicación de las suspensiones del ET queda condicionada a que correspondan al hecho
  (true) o se excluyen siempre para este personal (false)? -/
  enSuCaso : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

-- ref: RDL 5/2015 (TREBEP), permisos de nacimiento, adopción, del progenitor diferente
--      de la madre biológica y lactancia.
-- ref: ET, previsiones sobre suspensiones de los contratos de trabajo.
-- NO FORMALIZADO: el contenido concreto de cada permiso (duración, cuantía, requisitos)
-- vive en el TREBEP y no se reproduce aquí; sólo se formaliza su «de aplicación» y la
-- exclusión de las suspensiones del ET.
def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .efecto, destinatario := "al personal laboral de las Administraciones públicas",
    texto := "Resultarán de aplicación al personal laboral de las Administraciones públicas los permisos de nacimiento, adopción, del progenitor diferente de la madre biológica y lactancia regulados en el texto refundido de la Ley del Estatuto Básico del Empleado Público, aprobado por Real Decreto Legislativo 5/2015, de 30 de octubre",
    supuesto := fun s => s.personalLaboralAAPP && hechoProtegido s,
    conducta := fun s => s.permisoTREBEP },
  { id := "0.n2", modalidad := .efecto, destinatario := "a este personal",
    texto := "no siendo de aplicación a este personal, por tanto, las previsiones de la presente Ley sobre las suspensiones de los contratos de trabajo que, en su caso, corresponderían por los mismos supuestos de hecho",
    supuesto := fun s => s.personalLaboralAAPP && hechoProtegido s &&
      (!L.enSuCaso || s.suspensionETCorresponderia),
    conducta := fun _ => true }
]

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

/-- Personal laboral, nacimiento, permiso del TREBEP aplicado y suspensión del ET que
correspondería: ambos efectos en toda lectura. -/
example : veredictoEfecto "0.n1"
    { personalLaboralAAPP := true, nacimiento := true, permisoTREBEP := true,
      suspensionETCorresponderia := true } = .robusto := by decide +kernel

example : veredictoEfecto "0.n2"
    { personalLaboralAAPP := true, nacimiento := true, permisoTREBEP := true,
      suspensionETCorresponderia := true } = .robusto := by decide +kernel

/-- Lactancia con suspensión del ET que correspondería: la exclusión opera siempre. -/
example : veredictoEfecto "0.n2"
    { personalLaboralAAPP := true, lactancia := true, suspensionETCorresponderia := true }
    = .robusto := by decide +kernel

/-- Adopción sin suspensión del ET que correspondería: la exclusión sólo se produce si
«en su caso» se lee como exclusión incondicional. -/
example : veredictoEfecto "0.n2"
    { personalLaboralAAPP := true, adopcion := true, permisoTREBEP := true,
      suspensionETCorresponderia := false } = .interpretativo := by decide +kernel

/-- Sujeto que no es personal laboral de las Administraciones públicas: ningún efecto. -/
example : veredictoEfecto "0.n1"
    { personalLaboralAAPP := false, nacimiento := true, permisoTREBEP := true }
    = .contradictorio := by decide +kernel

/-- Personal laboral pero sin ninguno de los cuatro supuestos de hecho: ningún efecto. -/
example : veredictoEfecto "0.n1"
    { personalLaboralAAPP := true, permisoTREBEP := true } = .contradictorio := by decide +kernel

end ET.Da
