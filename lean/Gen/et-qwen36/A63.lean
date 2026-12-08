import LexBOE
/-!
# ET art. 63 — Comités de empresa

Modelado:
* Censos en número de personas trabajadoras; «cincuenta o más» es `≥ 50`.
* Una remisión a lo que concede el convenio colectivo («las que expresamente se les
  conceda») es un `Bool` de `Lectura`; los veredictos cuantifican sobre él.
-/

namespace ET.A63
open LexBOE

/-- Hechos de una situación sobre comités de empresa. -/
structure Caso where
  -- a63.1
  censo : Nat := 0                    -- personas trabajadoras del centro
  comiteConstituido : Bool := false   -- se ha constituido comité en el centro
  -- a63.2
  centrosBajoCincuenta : Nat := 0     -- centros (misma provincia o limítrofes) con censo < 50
  sumaCensosBajos : Nat := 0          -- suma de los censos de esos centros
  comiteConjunto : Bool := false      -- se ha constituido un comité de empresa conjunto
  centrosConCincuenta : Nat := 0      -- centros con censo ≥ 50
  comitesPropios : Bool := false      -- se han constituido comités propios en los ≥ 50
  comiteOtro : Bool := false          -- se ha constituido otro comité con los < 50
  -- a63.3
  convenioHabilita : Bool := false    -- existe convenio colectivo que lo habilita
  intercentrosPactado : Bool := false -- se ha pactado/constituido comité intercentros
  miembros : Nat := 0                 -- miembros del comité intercentros
  designadosDeComites : Bool := true  -- designados de entre componentes de comités de centro
  proporcionalidad : Bool := true     -- se guarda la proporcionalidad sindical
  arrogacion : Bool := false          -- el comité intercentros se arrogó funciones
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a63.3 «otras funciones que las que expresamente se les conceda en el convenio colectivo
  en que se acuerde su creación»: ¿está expresamente concedida la función arrogada? -/
  funcionConcedida : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a63.1
  -- «para la defensa de sus intereses» es una cláusula final de la definición (modalidad
  -- `definicion`, que no infringe); no condiciona ninguna regla, no se modela en `Lectura`.
  { id := "1.n1", modalidad := .definicion,
    texto := "El comité de empresa es el órgano representativo y colegiado del conjunto de los trabajadores en la empresa o centro de trabajo para la defensa de sus intereses",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "1.n2", modalidad := .obligacion, destinatario := "cada centro de trabajo",
    texto := "constituyéndose en cada centro de trabajo cuyo censo sea de cincuenta o más trabajadores",
    supuesto := fun s => s.censo ≥ 50, conducta := fun s => s.comiteConstituido },
  -- a63.2
  { id := "2.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "se constituirá un comité de empresa conjunto",
    supuesto := fun s => s.centrosBajoCincuenta ≥ 2 && s.sumaCensosBajos ≥ 50,
    conducta := fun s => s.comiteConjunto },
  { id := "2.n2", modalidad := .obligacion, destinatario := "los centros con cincuenta o más trabajadores",
    texto := "en los primeros se constituirán comités de empresa propios",
    supuesto := fun s => s.centrosConCincuenta ≥ 1 && s.centrosBajoCincuenta ≥ 1,
    conducta := fun s => s.comitesPropios },
  { id := "2.n3", modalidad := .obligacion, destinatario := "los centros con menos de cincuenta trabajadores",
    texto := "con todos los segundos se constituirá otro",
    supuesto := fun s => s.centrosConCincuenta ≥ 1 && s.centrosBajoCincuenta ≥ 1,
    conducta := fun s => s.comiteOtro },
  -- a63.3
  -- ref: convenio colectivo (norma colectiva; su contenido no se formaliza)
  -- «Solo por convenio colectivo» se traduce como el supuesto del permiso; el texto no
  -- formula una prohibición expresa de pactar sin convenio.
  { id := "3.n1", modalidad := .permiso,
    texto := "Solo por convenio colectivo podrá pactarse la constitución y funcionamiento de un comité intercentros",
    supuesto := fun s => s.convenioHabilita, conducta := fun s => s.intercentrosPactado },
  { id := "3.n2", modalidad := .obligacion, destinatario := "el comité intercentros",
    texto := "que serán designados de entre los componentes de los distintos comités de centro",
    supuesto := fun s => s.intercentrosPactado, conducta := fun s => s.designadosDeComites },
  { id := "3.n3", modalidad := .obligacion, destinatario := "el comité intercentros",
    texto := "se guardará la proporcionalidad de los sindicatos según los resultados electorales considerados globalmente",
    supuesto := fun s => s.intercentrosPactado, conducta := fun s => s.proporcionalidad },
  { id := "3.n4", modalidad := .prohibicion, destinatario := "Tales comités intercentros",
    texto := "no podrán arrogarse otras funciones que las que expresamente se les conceda en el convenio colectivo en que se acuerde su creación",
    supuesto := fun s => s.intercentrosPactado,
    conducta := fun s => s.arrogacion && !L.funcionConcedida },
  -- El límite «un máximo de trece miembros» se traduce como prohibición de excederlo.
  { id := "3.n5", modalidad := .prohibicion, destinatario := "comité intercentros",
    texto := "un máximo de trece miembros",
    supuesto := fun s => s.intercentrosPactado, conducta := fun s => s.miembros > 13 }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

-- a63.1: censo 50 y comité constituido → obligación cumplida en toda lectura.
example : veredictoConforme { censo := 50, comiteConstituido := true } = .robusto := by decide +kernel

-- a63.1: censo 60 sin constituir comité → infracción en toda lectura.
example : veredictoConforme { censo := 60, comiteConstituido := false } = .contradictorio := by decide +kernel

-- a63.1: censo 49 → no hay obligación de constituir comité.
example : veredictoConforme { censo := 49, comiteConstituido := false } = .robusto := by decide +kernel

-- a63.2: dos centros < 50 que suman ≥ 50 y comité conjunto constituido → conforme.
example : veredictoConforme { centrosBajoCincuenta := 2, sumaCensosBajos := 60, comiteConjunto := true } = .robusto := by decide +kernel

-- a63.2: mismos hechos pero sin comité conjunto → infracción.
example : veredictoConforme { centrosBajoCincuenta := 2, sumaCensosBajos := 60, comiteConjunto := false } = .contradictorio := by decide +kernel

-- a63.2: centros mixtos (uno ≥ 50, otro < 50) con comités propios y «otro» constituidos.
example : veredictoConforme { centrosConCincuenta := 1, centrosBajoCincuenta := 1, comitesPropios := true, comiteOtro := true } = .robusto := by decide +kernel

-- a63.3: intercentros pactado por convenio, 13 miembros, sin arrogación → conforme.
example : veredictoConforme { convenioHabilita := true, intercentrosPactado := true, miembros := 13 } = .robusto := by decide +kernel

-- a63.3: 14 miembros → se excede el máximo de trece, infracción en toda lectura.
example : veredictoConforme { convenioHabilita := true, intercentrosPactado := true, miembros := 14 } = .contradictorio := by decide +kernel

-- a63.3: arrogación de funciones → depende de si el convenio las concede expresamente.
example : veredictoConforme { convenioHabilita := true, intercentrosPactado := true, miembros := 13, arrogacion := true } = .interpretativo := by decide +kernel

end ET.A63
