import LexBOE
/-!
# Disposición adicional decimoquinta del ET

Aplicación de los límites de duración del contrato por obra o servicio determinados y al
encadenamiento de contratos en las Administraciones Públicas.

-- NO FORMALIZADO: apartados 1 y 2, literalmente «(Derogado)»: no contienen norma alguna.

Modelado del apartado 3:
* «solo se tendrán en cuenta los contratos celebrados en el ámbito…» se traduce como una
  prohibición de computar contratos ajenos al ámbito (n1). Los contratos de entidades se
  rigen por n2 (supuestos disjuntos), no por n1.
* Los organismos públicos, agencias y «demás entidades» quedan fuera del cómputo (n2); el
  término abierto «demás entidades…» es un `Bool` de `Lectura`.
* Las modalidades particulares de la LO 6/2001 u otras normas con rango de ley excluyen la
  aplicación del art. 15.5 (n3), que excepciona a n1 y n2.

-- ref: ET art. 15.5 (límite al encadenamiento de contratos)
-- ref: Ley Orgánica 6/2001, de 21 de diciembre, de Universidades
-/

namespace ET.Dadecimoquinta
open LexBOE

/-- Hechos de una situación de cómputo del límite al encadenamiento del art. 15.5 ET. -/
structure Caso where
  /-- ¿Se está aplicando el límite al encadenamiento del art. 15.5 ET? -/
  aplicandoLimite155 : Bool := true
  /-- ¿El contrato se celebró en el ámbito de una Administración Pública? -/
  contratoEnAmbito : Bool := true
  /-- ¿El contrato se celebró por un organismo público, agencia o entidad de derecho público? -/
  contratoEnEntidad : Bool := false
  /-- ¿La entidad es organismo público o agencia (listado expreso del texto)? -/
  esOrganismoOAgenicia : Bool := false
  /-- ¿La entidad tiene personalidad jurídica propia? -/
  personalidadJuridicaPropia : Bool := false
  /-- ¿La entidad está vinculada o dependiente de la Administración? -/
  vinculadaODependiente : Bool := false
  /-- ¿El contrato es una modalidad particular de la LO 6/2001 u otra norma con rango de ley? -/
  modalidadParticular : Bool := false
  /-- ¿El contrato se tiene en cuenta (se computa) para el límite? -/
  contratoComputado : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a3 «demás entidades de derecho público con personalidad jurídica propia vinculadas o
  dependientes de las mismas»: ¿la entidad es una de esas «demás entidades»? -/
  entidadEquiparable : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- «solo se tendrán en cuenta los contratos celebrados en el ámbito…»: prohibición de
  -- computar contratos ajenos al ámbito. Los contratos de entidades los rige n2.
  { id := "3.n1", modalidad := .prohibicion,
    texto := "solo se tendrán en cuenta los contratos celebrados en el ámbito de cada una de las Administraciones Públicas",
    supuesto := fun s => s.aplicandoLimite155 && !s.contratoEnAmbito && !s.contratoEnEntidad,
    conducta := fun s => s.contratoComputado },
  -- «sin que formen parte de ellas, a estos efectos, los organismos públicos, agencias y
  -- demás entidades…»: prohibición de computar contratos de entidades cualificadas.
  { id := "3.n2", modalidad := .prohibicion,
    texto := "sin que formen parte de ellas, a estos efectos, los organismos públicos, agencias y demás entidades de derecho público con personalidad jurídica propia vinculadas o dependientes de las mismas",
    supuesto := fun s => s.aplicandoLimite155 && s.contratoEnEntidad && s.personalidadJuridicaPropia &&
        s.vinculadaODependiente && (s.esOrganismoOAgenicia || L.entidadEquiparable),
    conducta := fun s => s.contratoComputado },
  -- «En todo caso, lo dispuesto en dicho artículo 15.5 no será de aplicación respecto de las
  -- modalidades particulares…»: excluye la aplicación del límite (excepción de n1 y n2).
  { id := "3.n3", modalidad := .efecto, excepcionDe := ["3.n1", "3.n2"],
    texto := "lo dispuesto en dicho artículo 15.5 no será de aplicación respecto de las modalidades particulares de contrato de trabajo contempladas en la Ley Orgánica 6/2001, de 21 de diciembre, de Universidades o en cualesquiera otras normas con rango de ley",
    supuesto := fun s => s.aplicandoLimite155 && s.modalidadParticular,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Contrato ajeno al ámbito y a las entidades, computado: infracción en toda lectura. -/
example : veredictoConforme { contratoEnAmbito := false, contratoComputado := true } = .contradictorio := by decide +kernel

/-- Contrato del ámbito de la Administración, computado: conforme. -/
example : veredictoConforme { contratoEnAmbito := true, contratoComputado := true } = .robusto := by decide +kernel

/-- Contrato de una entidad vinculada con personalidad propia, computado: sólo se infringe
si la entidad es de las «demás entidades» (término abierto). -/
example : veredictoConforme
    { contratoEnAmbito := false, contratoEnEntidad := true, personalidadJuridicaPropia := true,
      vinculadaODependiente := true, contratoComputado := true }
    = .interpretativo := by decide +kernel

/-- Organismo público listado expresamente: su contrato computado se infringe en toda lectura. -/
example : veredictoConforme
    { contratoEnAmbito := false, contratoEnEntidad := true, esOrganismoOAgenicia := true,
      personalidadJuridicaPropia := true, vinculadaODependiente := true, contratoComputado := true }
    = .contradictorio := by decide +kernel

/-- Modalidad particular de la LO 6/2001: el art. 15.5 no se aplica (efecto producido). -/
example : veredictoEfecto "3.n3" { modalidadParticular := true } = .robusto := by decide +kernel

/-- Con modalidad particular, aun computando un contrato ajeno al ámbito, hay conforme:
n3 excepciona a n1. -/
example : veredictoConforme
    { contratoEnAmbito := false, modalidadParticular := true, contratoComputado := true }
    = .robusto := by decide +kernel

end ET.Dadecimoquinta
