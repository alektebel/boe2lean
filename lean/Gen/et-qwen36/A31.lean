import LexBOE
/-!
# ET art. 31 — Gratificaciones extraordinarias

Modelado:
* El artículo no contiene términos abiertos (ni «causas justificadas», ni «razonable»,
  ni remisiones discretcionales al convenio): «el mes que se fije» y «la cuantía» son
  hechos objetivos del convenio o del acuerdo. Por eso `Lectura := Unit` y los
  veredictos sólo pueden ser robustos o contradictorios.
* «No obstante, podrá acordarse … que se prorrateen»: el prorrateo en doce mensualidades
  es un permiso del convenio colectivo que sustituye el abono de dos pagas separadas; se
  marca como excepción del derecho de n1 (así lo indica el «No obstante» del texto).
-/

namespace ET.A31
open LexBOE

/-- Hechos de una situación de gratificaciones extraordinarias. -/
structure Caso where
  /-- Pagas extraordinarias abonadas como gratificación separada al año. -/
  numGratificaciones : Nat := 0
  /-- Una de las pagas se abona con ocasión de las fiestas de Navidad. -/
  unaEnNavidad : Bool := false
  /-- Hay un mes fijado por convenio colectivo o por acuerdo. -/
  mesFijado : Bool := false
  /-- La otra paga se abona en el mes fijado. -/
  otraEnMesFijado : Bool := false
  /-- El convenio colectivo fija la cuantía de las gratificaciones. -/
  cuantiaFijada : Bool := false
  /-- El convenio colectivo acuerda el prorrateo en las doce mensualidades. -/
  prorrateoAcordado : Bool := false
  /-- Las gratificaciones se abonan prorrateadas en las doce mensualidades. -/
  pagadasProrrateadas : Bool := false
  deriving Repr

/-- El artículo no tiene términos abiertos: una sola lectura. -/
abbrev Lectura := Unit

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .derecho, destinatario := "El trabajador",
    texto := "El trabajador tiene derecho a dos gratificaciones extraordinarias al año, una de ellas con ocasión de las fiestas de Navidad y la otra en el mes que se fije por convenio colectivo o por acuerdo entre el empresario y los representantes legales de los trabajadores",
    supuesto := fun _ => true,
    conducta := fun s => s.numGratificaciones ≥ 2 && s.unaEnNavidad &&
      (!s.mesFijado || s.otraEnMesFijado) },
  { id := "n2", modalidad := .obligacion, destinatario := "convenio colectivo",
    texto := "Igualmente se fijará por convenio colectivo la cuantía de tales gratificaciones",
    supuesto := fun _ => true, conducta := fun s => s.cuantiaFijada },
  -- «No obstante»: el prorrateo en doce mensualidades sustituye las dos pagas separadas.
  { id := "n3", modalidad := .permiso, destinatario := "convenio colectivo",
    excepcionDe := ["n1"],
    texto := "podrá acordarse en convenio colectivo que las gratificaciones extraordinarias se prorrateen en las doce mensualidades",
    supuesto := fun s => s.prorrateoAcordado, conducta := fun s => s.pagadasProrrateadas }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Dos pagas, una en Navidad, la otra en el mes fijado y cuantía fijada: conforme. -/
example : veredictoConforme
    { numGratificaciones := 2, unaEnNavidad := true, mesFijado := true,
      otraEnMesFijado := true, cuantiaFijada := true } = .robusto := by decide +kernel

/-- Sólo una paga extra y sin prorrateo: se infringe el derecho de n1. -/
example : veredictoConforme
    { numGratificaciones := 1, unaEnNavidad := true, mesFijado := true,
      otraEnMesFijado := true, cuantiaFijada := true } = .contradictorio := by decide +kernel

/-- Dos pagas pero ninguna con ocasión de las fiestas de Navidad: n1 se infringe. -/
example : veredictoConforme
    { numGratificaciones := 2, unaEnNavidad := false, mesFijado := true,
      otraEnMesFijado := true, cuantiaFijada := true } = .contradictorio := by decide +kernel

/-- El convenio no fija la cuantía: se infringe la obligación de n2. -/
example : veredictoConforme
    { numGratificaciones := 2, unaEnNavidad := true, mesFijado := true,
      otraEnMesFijado := true, cuantiaFijada := false } = .contradictorio := by decide +kernel

/-- Prorrateo acordado y abonado: n3 excepciona n1, y la cuantía está fijada. -/
example : veredictoConforme
    { prorrateoAcordado := true, pagadasProrrateadas := true, cuantiaFijada := true }
    = .robusto := by decide +kernel

/-- Prorrateo acordado pero cuantía sin fijar: n2 sigue infringiéndose. -/
example : veredictoConforme
    { prorrateoAcordado := true, pagadasProrrateadas := true, cuantiaFijada := false }
    = .contradictorio := by decide +kernel

end ET.A31
