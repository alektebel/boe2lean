import LexBOE
/-!
# ET disposición adicional cuarta — Conceptos retributivos

Modelado:
* La disposición es una cláusula de mantenimiento: los conceptos retributivos
  reconocidos antes del 12/06/1994 se mantienen en los mismos términos hasta que
  un convenio colectivo establezca un régimen salarial que conlleve su
  desaparición o modificación. No hay términos abiertos ni discrecionales: el
  límite temporal es objetivo. Por eso `Lectura := Unit`.
* Las referencias a la Ley 11/1994, a la LPL y a la LISOS son referencias
  externas; no se formalizan (regla 6).
-/

namespace ET.Dacuaa
open LexBOE

/-- Hechos de una situación sobre conceptos retributivos. -/
structure Caso where
  /-- «que tuvieran reconocidos los trabajadores hasta el 12 de junio de 1994» -/
  conceptoReconocidoAntes : Bool := false
  /-- «por convenio colectivo se establezca un régimen salarial» -/
  convenioEstableceRegimen : Bool := false
  /-- «que conlleve la desaparición o modificación de dichos conceptos» -/
  regimenConllevaDesaparicionOModificacion : Bool := false
  deriving Repr

/-- La disposición no contiene términos abiertos: es una cláusula de
mantenimiento con un límite temporal objetivo («hasta que …»). -/
abbrev Lectura := Unit

/-- Normas de la disposición adicional cuarta. -/
def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .efecto,
    texto := "no afectarán a los conceptos retributivos que tuvieran reconocidos los trabajadores hasta el 12 de junio de 1994",
    supuesto := fun s => s.conceptoReconocidoAntes,
    conducta := fun _ => true },
  { id := "0.n2", modalidad := .efecto,
    texto := "se mantendrán en los mismos términos que rigieran en ese momento hasta que por convenio colectivo se establezca un régimen salarial que conlleve la desaparición o modificación de dichos conceptos",
    supuesto := fun s => s.conceptoReconocidoAntes &&
      !(s.convenioEstableceRegimen && s.regimenConllevaDesaparicionOModificacion),
    conducta := fun _ => true }
]

-- ref: Ley 11/1994, de 19 de mayo; texto articulado de la Ley de Procedimiento Laboral;
-- Ley sobre Infracciones y Sanciones en el Orden Social.

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Concepto reconocido antes del 12/06/1994: las modificaciones legales del salario
no lo afectan (efecto 0.n1). -/
example : veredictoEfecto "0.n1" { conceptoReconocidoAntes := true } = .robusto := by decide +kernel

/-- Concepto no reconocido antes de esa fecha: no cabe el efecto de intangibilidad. -/
example : veredictoEfecto "0.n1" { conceptoReconocidoAntes := false } = .contradictorio := by decide +kernel

/-- Concepto reconocido y sin convenio colectivo nuevo: se mantiene en los mismos
términos (efecto 0.n2). -/
example : veredictoEfecto "0.n2" { conceptoReconocidoAntes := true } = .robusto := by decide +kernel

/-- Concepto reconocido, pero el convenio colectivo establece un régimen salarial que
conlleva su modificación: cesa el mantenimiento. -/
example : veredictoEfecto "0.n2"
    { conceptoReconocidoAntes := true, convenioEstableceRegimen := true,
      regimenConllevaDesaparicionOModificacion := true } = .contradictorio := by decide +kernel

/-- El convenio establece un régimen salarial, pero no conlleva desaparición ni
modificación de los conceptos: el mantenimiento continúa. -/
example : veredictoEfecto "0.n2"
    { conceptoReconocidoAntes := true, convenioEstableceRegimen := true,
      regimenConllevaDesaparicionOModificacion := false } = .robusto := by decide +kernel

end ET.Dacuaa
