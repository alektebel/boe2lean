import LexBOE
/-!
# Disposición adicional undécima — Acreditación de la capacidad representativa
de las organizaciones sindicales.

Modelado:
* Una única obligación: las comunidades autónomas deben remitir *mensualmente* copia de las
  actas electorales registradas a la oficina pública estatal.
* «A los efectos de expedición de las certificaciones acreditativas de la capacidad
  representativa … prevista en el artículo 75.7» es una cláusula de finalidad/ámbito, no un
  término abierto. -- ref: ET art. 75.7
* Sin términos abiertos: `Lectura := Unit`.
-/

namespace ET.Daundecima
open LexBOE

/-- Hechos de una situación de remisión de actas electorales. -/
structure Caso where
  /-- ¿Existen actas electorales registradas que remitir? -/
  hayActasElectoralesRegistradas : Bool := false
  /-- ¿La comunidad autónoma remite copia de las actas? -/
  remiteCopia : Bool := false
  /-- ¿La remisión es mensual? -/
  remisionMensual : Bool := false
  deriving Repr

abbrev Lectura := Unit

def normas (L : Lectura) : Normas Caso := [
  -- La cláusula final «A los efectos de … art. 75.7» acota la finalidad de la obligación;
  -- el supuesto relevante es la existencia de actas registradas que remitir.
  { id := "0.n1", modalidad := .obligacion, destinatario := "las comunidades autónomas",
    texto := "las comunidades autónomas deberán remitir mensualmente copia de las actas electorales registradas a la oficina pública estatal",
    supuesto := fun s => s.hayActasElectoralesRegistradas,
    conducta := fun s => s.remiteCopia && s.remisionMensual }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Hay actas registradas y se remite mensualmente: conforme en toda lectura. -/
example : veredictoConforme
    { hayActasElectoralesRegistradas := true, remiteCopia := true, remisionMensual := true }
    = .robusto := by decide +kernel

/-- Hay actas registradas pero no se remite copia: infracción. -/
example : veredictoConforme
    { hayActasElectoralesRegistradas := true, remiteCopia := false }
    = .contradictorio := by decide +kernel

/-- No hay actas registradas: la obligación no llega a aplicar, conforme. -/
example : veredictoConforme
    { hayActasElectoralesRegistradas := false }
    = .robusto := by decide +kernel

/-- Se remite la copia pero no con periodicidad mensual: el mandato es mensual, infracción. -/
example : veredictoConforme
    { hayActasElectoralesRegistradas := true, remiteCopia := true, remisionMensual := false }
    = .contradictorio := by decide +kernel

end ET.Daundecima
