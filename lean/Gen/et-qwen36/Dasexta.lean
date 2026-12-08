import LexBOE
/-!
# Disposición adicional sexta — Representación institucional de los empresarios

Modelado:
* Porcentajes como `Nat` (por ciento entero): «diez por ciento o más» = `≥ 10`,
  «un mínimo del quince por ciento» = `≥ 15`. No hay duraciones ni dinero.
* La ambigüedad de «el X % de las empresas y trabajadores» (¿los dos conceptos por
  separado, o sobre el conjunto?) es un `Bool` de `Lectura`.
* «en los términos que se establezcan legalmente» es una remisión abierta a la ley: `Bool`.
-/

namespace ET.Dasexta
open LexBOE

/-- Hechos de una situación de representación institucional empresarial. -/
structure Caso where
  -- párrafo 1: capacidad representativa en el ámbito estatal
  ambitoEstatal : Bool := false
  pctEmpresasEstatal : Nat := 0      -- % de empresas (ámbito estatal)
  pctTrabajadoresEstatal : Nat := 0  -- % de trabajadores (ámbito estatal)
  pctConjuntoEstatal : Nat := 0      -- % sobre el conjunto empresas + trabajadores
  representacionInstitucional : Bool := false
  -- párrafo 2: representación en la comunidad autónoma
  ambitoAutonomico : Bool := false
  pctEmpresariosCA : Nat := 0
  pctTrabajadoresCA : Nat := 0
  pctConjuntoCA : Nat := 0
  integradaEnFederacionEstatal : Bool := false
  representadaEnCA : Bool := false
  -- párrafo 3: cesiones de inmuebles patrimoniales públicos
  masRepresentativa : Bool := false
  capacidadCesion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «el diez por ciento o más de las empresas y trabajadores»: ¿exige el 10 % tanto de
  empresas como de trabajadores (true) o se valora sobre el conjunto (false)? -/
  umbralEstatalEnAmbos : Bool
  /-- a2 «un mínimo del quince por ciento de los empresarios y trabajadores»: ¿ídem? -/
  umbralAutonomicoEnAmbos : Bool
  /-- a3 «en los términos que se establezcan legalmente»: remisión a la ley; ¿los términos
  legales permiten la cesión? -/
  terminosLegalesPermiten : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

/-- ¿Se alcanza el 10 % del párrafo 1? -/
def cumpleDiez (L : Lectura) (s : Caso) : Bool :=
  if L.umbralEstatalEnAmbos then s.pctEmpresasEstatal ≥ 10 && s.pctTrabajadoresEstatal ≥ 10
  else s.pctConjuntoEstatal ≥ 10

/-- ¿Se alcanza el 15 % del párrafo 2? -/
def cumpleQuince (L : Lectura) (s : Caso) : Bool :=
  if L.umbralAutonomicoEnAmbos then s.pctEmpresariosCA ≥ 15 && s.pctTrabajadoresCA ≥ 15
  else s.pctConjuntoCA ≥ 15

def normas (L : Lectura) : Normas Caso := [
  -- a1. La cláusula «que la tengan prevista» rige sobre las entidades ante las que se
  -- ostenta la representación (Áreas Públicas y organismos), no sobre la asociación; queda
  -- fuera del supuesto. «en defensa de intereses generales» es finalidad, no regla.
  { id := "1.n1", modalidad := .definicion, destinatario := "las asociaciones empresariales",
    texto := "se entenderá que gozan de esta capacidad representativa las asociaciones empresariales que cuenten con el diez por ciento o más de las empresas y trabajadores en el ámbito estatal",
    supuesto := fun s => s.ambitoEstatal && cumpleDiez L s,
    conducta := fun s => s.representacionInstitucional },
  -- a2
  { id := "2.n1", modalidad := .permiso, destinatario := "las asociaciones empresariales de comunidad autónoma",
    texto := "podrán también estar representadas las asociaciones empresariales de comunidad autónoma que cuenten en esta con un mínimo del quince por ciento de los empresarios y trabajadores",
    supuesto := fun s => s.ambitoAutonomico && cumpleQuince L s,
    conducta := fun s => s.representadaEnCA },
  -- Excepción marcada en el texto: «No estarán comprendidas en este supuesto…».
  { id := "2.n2", modalidad := .prohibicion, excepcionDe := ["2.n1"],
    texto := "No estarán comprendidas en este supuesto las asociaciones empresariales que estén integradas en federaciones o confederaciones de ámbito estatal",
    supuesto := fun s => s.ambitoAutonomico && cumpleQuince L s && s.integradaEnFederacionEstatal,
    conducta := fun s => s.representadaEnCA },
  -- a3. ref: la condición de «más representativas» se fija en la legislación sindical;
  -- ref: las cesiones se regulan legalmente («en los términos que se establezcan legalmente»).
  { id := "3.n1", modalidad := .derecho,
    destinatario := "Las organizaciones empresariales que tengan la condición de más representativas con arreglo a esta disposición adicional",
    texto := "gozarán de capacidad para obtener cesiones temporales del uso de inmuebles patrimoniales públicos en los términos que se establezcan legalmente",
    supuesto := fun s => s.masRepresentativa,
    conducta := fun s => s.capacidadCesion || !L.terminosLegalesPermiten }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoInfraccion (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

-- a1: la definición nunca infringe; conforme en toda lectura.
example : veredictoConforme { ambitoEstatal := true, pctEmpresasEstatal := 10, pctTrabajadoresEstatal := 10, pctConjuntoEstatal := 10, representacionInstitucional := true } = .robusto := by decide +kernel

example : veredictoConforme { ambitoEstatal := true, pctEmpresasEstatal := 20, pctTrabajadoresEstatal := 20, pctConjuntoEstatal := 20, representacionInstitucional := true } = .robusto := by decide +kernel

example : veredictoConforme { ambitoEstatal := true, pctEmpresasEstatal := 5, pctTrabajadoresEstatal := 5, pctConjuntoEstatal := 5 } = .robusto := by decide +kernel

-- a2
example : veredictoConforme { ambitoAutonomico := true, pctEmpresariosCA := 20, pctTrabajadoresCA := 20, pctConjuntoCA := 20, integradaEnFederacionEstatal := false, representadaEnCA := true } = .robusto := by decide +kernel

example : veredictoConforme { ambitoAutonomico := true, pctEmpresariosCA := 20, pctTrabajadoresCA := 20, pctConjuntoCA := 20, integradaEnFederacionEstatal := true, representadaEnCA := true } = .contradictorio := by decide +kernel

example : veredictoInfraccion "2.n2" { ambitoAutonomico := true, pctEmpresariosCA := 15, pctTrabajadoresCA := 10, pctConjuntoCA := 16, integradaEnFederacionEstatal := true, representadaEnCA := true } = .interpretativo := by decide +kernel

-- a3
example : veredictoConforme { masRepresentativa := true, capacidadCesion := true } = .robusto := by decide +kernel

example : veredictoConforme { masRepresentativa := false, capacidadCesion := false } = .robusto := by decide +kernel

example : veredictoInfraccion "3.n1" { masRepresentativa := true, capacidadCesion := false } = .interpretativo := by decide +kernel

end ET.Dasexta
