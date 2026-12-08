import LexBOE
/-!
# ET art. 24 — Ascensos

Modelado:
* No hay duraciones ni cuantías monetarias en este artículo.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* La modalidad de 1.n1 y 1.n2 es `obligacion` (no `efecto`): el texto impone a la empresa
  el deber de producir ascensos de conformidad con el convenio/acuerdo y considerando los
  factores legales, no una consecuencia jurídica automática.
-/

namespace ET.A24
open LexBOE

/-- Hechos de una situación de ascensos y promoción profesional. -/
structure Caso where
  hayAscenso : Bool := false
  hayPromocionProfesional : Bool := false
  convenioRegula : Bool := false
  acuerdoRegula : Bool := false
  ascensoConformeConvenio : Bool := false
  ascensoConformeAcuerdo : Bool := false
  seConsideraFormacion : Bool := false
  seConsideranMeritos : Bool := false
  seConsideraAntiguedad : Bool := false
  seConsideranFacultades : Bool := false
  criteriosPersiguenNoDiscriminacion : Bool := false
  hayDiscriminacionDirecta : Bool := false
  hayDiscriminacionIndirecta : Bool := false
  hayMedidasAccionPositiva : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a24.1 «teniendo en cuenta la formación, méritos, antigüedad del trabajador, así como
  las facultades organizativas del empresario»: ¿se exige considerar cada factor
  individualmente (true) o basta con que la decisión los valore en conjunto (false)? -/
  exigeConsideracionIntegral : Bool
  /-- a24.2 «criterios y sistemas que tengan como objetivo garantizar la ausencia de
  discriminación»: ¿los criterios deben lograr realmente la ausencia de discriminación
  (true) o basta con que la persigan como objetivo (false)? -/
  criteriosDebenGarantizar : Bool
  /-- a24.2 «medidas de acción positiva dirigidas a eliminar o compensar situaciones de
  discriminación»: ¿las medidas son adecuadas para eliminar o compensar la discriminación? -/
  medidasAdecuadas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a24.1, frase 1: los ascensos se producen conforme a convenio o, en su defecto, acuerdo colectivo
  { id := "1.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "Los ascensos dentro del sistema de clasificación profesional se producirán conforme a lo que se establezca en convenio o, en su defecto, en acuerdo colectivo entre la empresa y los representantes de los trabajadores",
    supuesto := fun s => s.hayAscenso && (s.convenioRegula || s.acuerdoRegula),
    conducta := fun s => if s.convenioRegula then s.ascensoConformeConvenio else s.ascensoConformeAcuerdo },
  -- a24.1, frase 2: en todo caso, teniendo en cuenta formación, méritos, antigüedad y facultades
  { id := "1.n2", modalidad := .obligacion, destinatario := "la empresa",
    texto := "los ascensos se producirán teniendo en cuenta la formación, méritos, antigüedad del trabajador, así como las facultades organizativas del empresario",
    supuesto := fun s => s.hayAscenso,
    conducta := fun s =>
      if L.exigeConsideracionIntegral
      then s.seConsideraFormacion && s.seConsideranMeritos && s.seConsideraAntiguedad && s.seConsideranFacultades
      else s.seConsideraFormacion || s.seConsideranMeritos || s.seConsideraAntiguedad || s.seConsideranFacultades },
  -- a24.2: ascensos y promoción se ajustan a criterios sin discriminación
  { id := "2.n1", modalidad := .obligacion, destinatario := "la empresa",
    texto := "Los ascensos y la promoción profesional en la empresa se ajustarán a criterios y sistemas que tengan como objetivo garantizar la ausencia de discriminación, tanto directa como indirecta, entre mujeres y hombres",
    supuesto := fun s => s.hayAscenso || s.hayPromocionProfesional,
    conducta := fun s =>
      if L.criteriosDebenGarantizar
      then s.criteriosPersiguenNoDiscriminacion && !s.hayDiscriminacionDirecta && !s.hayDiscriminacionIndirecta
      else s.criteriosPersiguenNoDiscriminacion },
  -- a24.2: permiso para establecer medidas de acción positiva
  { id := "2.n2", modalidad := .permiso, destinatario := "la empresa",
    texto := "pudiendo establecerse medidas de acción positiva dirigidas a eliminar o compensar situaciones de discriminación",
    supuesto := fun s => (s.hayDiscriminacionDirecta || s.hayDiscriminacionIndirecta) && L.medidasAdecuadas,
    conducta := fun s => s.hayMedidasAccionPositiva }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Ascenso conforme a convenio, todos los factores considerados, sin discriminación:
conforme en toda lectura. -/
example : veredictoConforme
    { hayAscenso := true, convenioRegula := true, ascensoConformeConvenio := true,
      seConsideraFormacion := true, seConsideranMeritos := true, seConsideraAntiguedad := true,
      seConsideranFacultades := true, criteriosPersiguenNoDiscriminacion := true }
    = .robusto := by decide +kernel

/-- Ascenso no conforme al convenio y sin factores considerados: infracción en toda lectura. -/
example : veredictoConforme
    { hayAscenso := true, convenioRegula := true, ascensoConformeConvenio := false }
    = .contradictorio := by decide +kernel

/-- Ascenso conforme al convenio pero sólo se considera la formación: la obligación de
«tener en cuenta» todos los factores depende de la lectura. -/
example : veredictoConforme
    { hayAscenso := true, convenioRegula := true, ascensoConformeConvenio := true,
      seConsideraFormacion := true, criteriosPersiguenNoDiscriminacion := true }
    = .interpretativo := by decide +kernel

/-- Criterios que persiguen la no discriminación pero ésta se produce: la obligación de
«garantizar» la ausencia de discriminación depende de la lectura. -/
example : veredictoConforme
    { hayAscenso := true, convenioRegula := true, ascensoConformeConvenio := true,
      seConsideraFormacion := true, seConsideranMeritos := true, seConsideraAntiguedad := true,
      seConsideranFacultades := true, criteriosPersiguenNoDiscriminacion := true,
      hayDiscriminacionDirecta := true }
    = .interpretativo := by decide +kernel

/-- Sin convenio pero con acuerdo colectivo, y el ascenso no se conforma: infracción en toda
lectura. -/
example : veredictoConforme
    { hayAscenso := true, acuerdoRegula := true, ascensoConformeAcuerdo := false,
      seConsideraFormacion := true, seConsideranMeritos := true, seConsideraAntiguedad := true,
      seConsideranFacultades := true, criteriosPersiguenNoDiscriminacion := true }
    = .contradictorio := by decide +kernel

/-- Sin ascenso ni promoción: ninguna norma aplica, conforme en toda lectura. -/
example : veredictoConforme { hayAscenso := false } = .robusto := by decide +kernel

/-- Discriminación con criterios que no la persiguen: infracción en toda lectura. -/
example : veredictoConforme
    { hayAscenso := true, convenioRegula := true, ascensoConformeConvenio := true,
      seConsideraFormacion := true, seConsideranMeritos := true, seConsideraAntiguedad := true,
      seConsideranFacultades := true, criteriosPersiguenNoDiscriminacion := false,
      hayDiscriminacionDirecta := true }
    = .contradictorio := by decide +kernel

/-- Promoción profesional (no ascenso) con criterios no discriminatorios: conforme en toda
lectura. -/
example : veredictoConforme
    { hayPromocionProfesional := true, criteriosPersiguenNoDiscriminacion := true }
    = .robusto := by decide +kernel

end ET.A24
