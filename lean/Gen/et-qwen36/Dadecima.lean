import LexBOE
/-!
# ET disposición adicional décima — Cláusulas de los convenios colectivos referidas al
cumplimiento de la edad ordinaria de jubilación.

Modelado:
* Edades en años (`Nat`); tasas de ocupación en porcentaje entero (`Nat`).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* La cláusula del apartado 1 (límite de 68 años) y la del apartado 2 (límite rebajado a la
  edad ordinaria de jubilación) se distinguen con `clausulaExcepcional`.
-/

namespace ET.Dadecima
open LexBOE

/-- Hechos de una situación de extinción por edad en aplicación de cláusula de convenio. -/
structure Caso where
  convenioEstableceClausula : Bool := false
  extincionContrato : Bool := false
  clausulaExcepcional : Bool := false        -- la cláusula aplica el límite rebajado del apartado 2
  edadTrabajador : Nat := 0                  -- años
  edadOrdinariaJubilacion : Nat := 67        -- fijada por la normativa de Seguridad Social
  requisitosPension100 : Bool := false       -- requisitos para el 100 % de la pensión contributiva
  contrataRelevoGeneracional : Bool := false -- contratación indefinida y a tiempo completo
  tasaOcupacionMujeres : Nat := 0            -- % de mujeres ocupadas en el ámbito del convenio
  tasaCnaeAdscrita : Nat := 0                -- % de empleadas en el CNAE de la persona afectada
  contrataMujer : Bool := false
  comunicacionRepresentantes : Bool := false
  comunicacionTrabajadora : Bool := false
  administracionFacilitaTasa : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- 1.b «como objetivo coherente de política de empleo expresado en el convenio colectivo»:
  ¿el objetivo del convenio es un objetivo coherente de política de empleo? -/
  objetivoCoherente : Bool
  /-- 2 «con el objetivo de alcanzar la igualdad real y efectiva entre mujeres y hombres»:
  ¿se alcanza la igualdad real y efectiva? -/
  igualdadRealEfectiva : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- apartado 1
  { id := "1.n1", modalidad := .permiso, destinatario := "los convenios colectivos",
    texto := "los convenios colectivos podrán establecer cláusulas que posibiliten la extinción del contrato de trabajo por el cumplimiento por el trabajador de una edad igual o superior a 68 años",
    supuesto := fun s => s.convenioEstableceClausula,
    conducta := fun s => s.extincionContrato && s.edadTrabajador ≥ 68 },
  { id := "1.n2", modalidad := .obligacion,
    destinatario := "La persona trabajadora afectada por la extinción del contrato de trabajo",
    texto := "deberá reunir los requisitos exigidos por la normativa de Seguridad Social para tener derecho al cien por ciento de la pensión ordinaria de jubilación en su modalidad contributiva",
    supuesto := fun s => s.extincionContrato && !s.clausulaExcepcional,
    conducta := fun s => s.requisitosPension100 },
  { id := "1.n3", modalidad := .obligacion, destinatario := "la medida",
    texto := "La medida deberá vincularse, como objetivo coherente de política de empleo expresado en el convenio colectivo, al relevo generacional a través de la contratación indefinida y a tiempo completo de, al menos, un nuevo trabajador o trabajadora",
    supuesto := fun s => s.extincionContrato && !s.clausulaExcepcional,
    conducta := fun s => s.contrataRelevoGeneracional && L.objetivoCoherente },
  -- apartado 2
  -- «Excepcionalmente»: el apartado 2 excepciona el límite de 68 años del apartado 1.
  { id := "2.n1", modalidad := .permiso, excepcionDe := ["1.n1"],
    texto := "el límite del apartado anterior podrá rebajarse hasta la edad ordinaria de jubilación fijada por la normativa de Seguridad Social",
    supuesto := fun s => s.tasaOcupacionMujeres < 20 && L.igualdadRealEfectiva,
    conducta := fun s => s.clausulaExcepcional && s.edadTrabajador ≥ s.edadOrdinariaJubilacion },
  -- ref: RD 713/2010, art. 6.2 y anexo 1 (actividades económicas de referencia, REGCON)
  { id := "2.n2", modalidad := .definicion,
    texto := "Las actividades económicas que se tomarán como referencia para determinar el cumplimiento de esta condición estará definida por los códigos de la Clasificación Nacional de Actividades Económicas (CNAE) en vigor en cada momento",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "2.n3", modalidad := .obligacion, destinatario := "La Administración de la Seguridad Social",
    texto := "La Administración de la Seguridad Social facilitará la tasa de ocupación de las trabajadoras respecto de la totalidad de trabajadores por cuenta ajena en cada una de las CNAE correspondientes en la fecha de constitución de la comisión negociadora del convenio",
    supuesto := fun _ => true, conducta := fun s => s.administracionFacilitaTasa },
  -- «La aplicación de esta excepción exigirá, además, el cumplimiento de los siguientes requisitos»
  -- (a) — ref: normativa de Seguridad Social (LGSS art. 205)
  { id := "2.n4", modalidad := .obligacion,
    destinatario := "La persona afectada por la extinción del contrato de trabajo",
    texto := "deberá reunir los requisitos exigidos por la normativa de Seguridad Social para tener derecho al cien por ciento de la pensión ordinaria de jubilación en su modalidad contributiva",
    supuesto := fun s => s.extincionContrato && s.clausulaExcepcional && s.tasaOcupacionMujeres < 20 && L.igualdadRealEfectiva,
    conducta := fun s => s.requisitosPension100 },
  -- (b)
  { id := "2.n5", modalidad := .obligacion,
    texto := "concurra una tasa de ocupación de empleadas inferior al 20 por ciento sobre el total de personas trabajadoras a la fecha de efectos de la decisión extintiva",
    supuesto := fun s => s.extincionContrato && s.clausulaExcepcional && s.tasaOcupacionMujeres < 20 && L.igualdadRealEfectiva,
    conducta := fun s => s.tasaCnaeAdscrita < 20 },
  { id := "2.n6", modalidad := .definicion,
    texto := "Este CNAE será el que resulte aplicable para la determinación de los tipos de cotización para la cobertura de las contingencias de accidentes de trabajo y enfermedades profesionales",
    supuesto := fun _ => true, conducta := fun _ => true },
  -- (c)
  { id := "2.n7", modalidad := .obligacion,
    texto := "deberá llevar aparejada simultáneamente la contratación indefinida y a tiempo completo de, al menos, una mujer en la mencionada actividad",
    supuesto := fun s => s.extincionContrato && s.clausulaExcepcional && s.tasaOcupacionMujeres < 20 && L.igualdadRealEfectiva,
    conducta := fun s => s.contrataMujer },
  { id := "2.n8", modalidad := .obligacion, destinatario := "la empresa",
    texto := "será con carácter previo comunicada por la empresa a los representantes legales de los trabajadores y a la propia persona trabajadora afectada",
    supuesto := fun s => s.extincionContrato && s.clausulaExcepcional && s.tasaOcupacionMujeres < 20 && L.igualdadRealEfectiva,
    conducta := fun s => s.comunicacionRepresentantes && s.comunicacionTrabajadora }
]
-- NO FORMALIZADO: «En aras de favorecer la prolongación de la vida laboral» y «coadyuvando a
-- superar la segregación ocupacional por género» son cláusulas de motivación sin contenido
-- regulatorio propio.
-- NO FORMALIZADO: «La aplicación de esta excepción exigirá, además, el cumplimiento de los
-- siguientes requisitos» es sólo el anuncio de los requisitos a), b) y c) (2.n4, 2.n5, 2.n7).

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Extinción a los 68 años sin reunir los requisitos de la pensión: infracción en toda lectura. -/
example : veredictoConforme { extincionContrato := true, edadTrabajador := 68, convenioEstableceClausula := true } = .contradictorio := by decide +kernel

/-- Extinción a los 68 años, con requisitos de pensión pero sin contratación de relevo:
infracción en toda lectura. -/
example : veredictoConforme { extincionContrato := true, edadTrabajador := 68, convenioEstableceClausula := true, requisitosPension100 := true } = .contradictorio := by decide +kernel

/-- Todo cumplido salvo que el convenio exprese un «objetivo coherente de política de empleo»:
depende de la lectura. -/
example : veredictoConforme { extincionContrato := true, edadTrabajador := 68, convenioEstableceClausula := true, requisitosPension100 := true, contrataRelevoGeneracional := true } = .interpretativo := by decide +kernel

/-- Cláusula de convenio sin extinción: conforme en toda lectura. -/
example : veredictoConforme { convenioEstableceClausula := true } = .robusto := by decide +kernel

/-- Excepción del apartado 2 aplicada sin requisitos de pensión: depende de si se alcanza la
«igualdad real y efectiva». -/
example : veredictoConforme { extincionContrato := true, clausulaExcepcional := true, edadTrabajador := 67, tasaOcupacionMujeres := 15, requisitosPension100 := false, tasaCnaeAdscrita := 10, contrataMujer := true, comunicacionRepresentantes := true, comunicacionTrabajadora := true } = .interpretativo := by decide +kernel

/-- La Administración no facilita la tasa de ocupación: infracción en toda lectura. -/
example : veredictoConforme { administracionFacilitaTasa := false } = .contradictorio := by decide +kernel

/-- Excepción del apartado 2 plenamente cumplida: conforme en toda lectura. -/
example : veredictoConforme { extincionContrato := true, clausulaExcepcional := true, edadTrabajador := 67, tasaOcupacionMujeres := 15, requisitosPension100 := true, tasaCnaeAdscrita := 10, contrataMujer := true, comunicacionRepresentantes := true, comunicacionTrabajadora := true } = .robusto := by decide +kernel

/-- Excepción aplicada sin contratar a una mujer: depende de la lectura de «igualdad real y
efectiva». -/
example : veredictoConforme { extincionContrato := true, clausulaExcepcional := true, tasaOcupacionMujeres := 15, requisitosPension100 := true, tasaCnaeAdscrita := 10, contrataMujer := false, comunicacionRepresentantes := true, comunicacionTrabajadora := true } = .interpretativo := by decide +kernel

end ET.Dadecima
