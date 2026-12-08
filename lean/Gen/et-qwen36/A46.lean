import LexBOE
/-!
# ET art. 46 — Excedencias

Modelado:
* Duraciones en días; «mes» = 30 días, «año» = 12 meses (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Las reglas deónticas se codifican con la modalidad indicada en el texto; los términos
  abiertos («razones fundadas», «categoría equivalente», «igual o similar categoría»,
  «supuestos colectivamente acordados», «régimen y efectos que allí se prevean»,
  «duración mayor por negociación colectiva») nunca se resuelven dentro de una regla.
-/

namespace ET.A46
open LexBOE

def mes : Nat := 30
def anio : Nat := 12 * mes

/-- Hechos de una situación de excedencia. -/
structure Caso where
  -- a1
  excedenciaForzosa : Bool := false
  designacionCargoPublico : Bool := false
  conservacionPuesto : Bool := false
  computoAntiguedad : Bool := false
  ceseEnCargoPublico : Bool := false
  reingresoSolicitado : Bool := false
  diasHastaSolicitud : Nat := 0
  -- a2
  antiguedadEmpresa : Nat := 0
  excedenciaVoluntariaSolicitada : Bool := false
  plazoExcedencia : Nat := 0
  excedenciaAnterior : Bool := false
  hanTranscurridoCuatroAnios : Bool := false
  -- a3
  cuidadoHijo : Bool := false
  excedenciaHijoConcedida : Bool := false
  duracionExcedenciaHijo : Nat := 0
  cuidadoFamiliar : Bool := false
  familiarNoPuedeValerse : Bool := false
  familiarSinActividadRetribuida : Bool := false
  excedenciaFamiliarConcedida : Bool := false
  duracionExcedenciaFamiliar : Nat := 0
  dosTrabajadoresMismoSujeto : Bool := false
  empresaLimitaEjercicioSimultaneo : Bool := false
  motivadasPorEscrito : Bool := false
  planAlternativoOfrecido : Bool := false
  nuevoSujetoCausante : Bool := false
  finExcedenciaAnterior : Bool := false
  enExcedencia : Bool := false
  transcurridoPrimerAnio : Bool := false
  reservaPuesto : Bool := false
  fraccionada : Bool := false
  computoAntiguedadExcedencia : Bool := false
  asistenciaCursos : Bool := false
  empresaConvoca : Bool := false
  familiaNumerosa : Bool := false
  categoriaEspecial : Bool := false
  mismaDuracionRegimenOtroProgenitor : Bool := false
  mesesReserva : Nat := 0
  -- a4
  funcionesSindicales : Bool := false
  excedenciaSindicalSolicitada : Bool := false
  -- a5
  enExcedenciaVoluntaria : Bool := false
  reingresoPreferente : Bool := false
  vacantesIgualOSimilar : Bool := false
  -- a6
  excedenciaColectiva : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición, con la frase literal del texto. -/
structure Lectura where
  /-- a3 «salvo que se establezca una duración mayor por negociación colectiva» -/
  convenioDuracionMayor : Bool
  /-- a3 «por razones fundadas y objetivas de funcionamiento debidamente motivadas por escrito» -/
  razonesFundadas : Bool
  /-- a3 «categoría equivalente» -/
  categoriaEquivalente : Bool
  /-- a5 «de igual o similar categoría a la suya» -/
  igualOSimilar : Bool
  /-- a6 «otros supuestos colectivamente acordados» -/
  supuestosAcordados : Bool
  /-- a6 «con el régimen y los efectos que allí se prevean» -/
  regimenPreve : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
    [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .definicion,
    texto := "La excedencia podrá ser voluntaria o forzosa",
    supuesto := fun _ => true, conducta := fun s => s.excedenciaForzosa },
  { id := "1.n2", modalidad := .derecho,
    texto := "dará derecho a la conservación del puesto y al cómputo de la antigüedad de su vigencia",
    supuesto := fun s => s.excedenciaForzosa,
    conducta := fun s => s.conservacionPuesto && s.computoAntiguedad },
  { id := "1.n3", modalidad := .obligacion, destinatario := "la empresa",
    texto := "se concederá por la designación o elección para un cargo público que imposibilite la asistencia al trabajo",
    supuesto := fun s => s.designacionCargoPublico,
    conducta := fun s => s.excedenciaForzosa },
  { id := "1.n4", modalidad := .obligacion, destinatario := "la persona trabajadora",
    texto := "El reingreso deberá ser solicitado dentro del mes siguiente al cese en el cargo público",
    supuesto := fun s => s.ceseEnCargoPublico,
    conducta := fun s => s.reingresoSolicitado && s.diasHastaSolicitud ≤ mes },
  -- a2
  { id := "2.n1", modalidad := .derecho, destinatario := "El trabajador",
    texto := "tiene derecho a que se le reconozca la posibilidad de situarse en excedencia voluntaria",
    supuesto := fun s => s.antiguedadEmpresa ≥ anio,
    conducta := fun s => s.excedenciaVoluntariaSolicitada },
  { id := "2.n2", modalidad := .prohibicion,
    texto := "por un plazo no menor a cuatro meses",
    supuesto := fun s => s.excedenciaVoluntariaSolicitada,
    conducta := fun s => s.plazoExcedencia < 4 * mes },
  { id := "2.n3", modalidad := .prohibicion,
    texto := "no mayor a cinco años",
    supuesto := fun s => s.excedenciaVoluntariaSolicitada,
    conducta := fun s => s.plazoExcedencia > 5 * anio },
  { id := "2.n4", modalidad := .prohibicion,
    texto := "Este derecho solo podrá ser ejercitado otra vez por el mismo trabajador si han transcurrido cuatro años desde el final de la anterior excedencia voluntaria",
    supuesto := fun s => s.excedenciaAnterior,
    conducta := fun s => s.excedenciaVoluntariaSolicitada && !s.hanTranscurridoCuatroAnios },
  -- a3
  { id := "3.n1", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "tendrán derecho a un periodo de excedencia de duración no superior a tres años para atender al cuidado de cada hijo",
    supuesto := fun s => s.cuidadoHijo,
    conducta := fun s => s.excedenciaHijoConcedida },
  { id := "3.n2", modalidad := .prohibicion,
    texto := "de duración no superior a tres años",
    supuesto := fun s => s.cuidadoHijo,
    conducta := fun s => s.duracionExcedenciaHijo > 3 * anio },
  { id := "3.n3", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "También tendrán derecho a un periodo de excedencia, de duración no superior a dos años",
    supuesto := fun s => s.cuidadoFamiliar && s.familiarNoPuedeValerse && s.familiarSinActividadRetribuida,
    conducta := fun s => s.excedenciaFamiliarConcedida },
  { id := "3.n4", modalidad := .prohibicion,
    texto := "de duración no superior a dos años",
    supuesto := fun s => s.cuidadoFamiliar && s.familiarNoPuedeValerse && s.familiarSinActividadRetribuida,
    conducta := fun s => s.duracionExcedenciaFamiliar > 2 * anio },
  { id := "3.n5", modalidad := .permiso, excepcionDe := ["3.n4"],
    texto := "salvo que se establezca una duración mayor por negociación colectiva",
    supuesto := fun _ => L.convenioDuracionMayor,
    conducta := fun _ => true },
  { id := "3.n6", modalidad := .permiso, destinatario := "la empresa",
    texto := "la empresa podrá limitar su ejercicio simultáneo por razones fundadas y objetivas de funcionamiento debidamente motivadas por escrito",
    supuesto := fun s => s.dosTrabajadoresMismoSujeto,
    conducta := fun s => s.empresaLimitaEjercicioSimultaneo && L.razonesFundadas && s.motivadasPorEscrito },
  { id := "3.n7", modalidad := .obligacion, destinatario := "la empresa",
    texto := "debiendo en tal caso la empresa ofrecer un plan alternativo que asegure el disfrute de ambas personas trabajadoras y que posibilite el ejercicio de los derechos de conciliación",
    supuesto := fun s => s.empresaLimitaEjercicioSimultaneo,
    conducta := fun s => s.planAlternativoOfrecido },
  { id := "3.n8", modalidad := .efecto,
    texto := "el inicio de la misma dará fin al que, en su caso, se viniera disfrutando",
    supuesto := fun s => s.nuevoSujetoCausante,
    conducta := fun s => s.finExcedenciaAnterior },
  { id := "3.n9", modalidad := .derecho,
    texto := "Durante el primer año tendrá derecho a la reserva de su puesto de trabajo",
    supuesto := fun s => s.enExcedencia && !s.transcurridoPrimerAnio,
    conducta := fun s => s.reservaPuesto },
  { id := "3.n10", modalidad := .efecto,
    texto := "Transcurrido dicho plazo, la reserva quedará referida a un puesto de trabajo del mismo grupo profesional o categoría equivalente",
    supuesto := fun s => s.enExcedencia && s.transcurridoPrimerAnio,
    conducta := fun s => s.reservaPuesto && L.categoriaEquivalente },
  { id := "3.n11", modalidad := .permiso,
    texto := "cuyo periodo de duración podrá disfrutarse de forma fraccionada",
    supuesto := fun s => s.enExcedencia,
    conducta := fun s => s.fraccionada },
  { id := "3.n12", modalidad := .efecto,
    texto := "será computable a efectos de antigüedad",
    supuesto := fun s => s.enExcedencia,
    conducta := fun s => s.computoAntiguedadExcedencia },
  { id := "3.n13", modalidad := .derecho,
    texto := "el trabajador tendrá derecho a la asistencia a cursos de formación profesional",
    supuesto := fun s => s.enExcedencia,
    conducta := fun s => s.asistenciaCursos },
  { id := "3.n14", modalidad := .obligacion, destinatario := "la empresa",
    texto := "a cuya participación deberá ser convocado por la empresa",
    supuesto := fun s => s.enExcedencia,
    conducta := fun s => s.empresaConvoca },
  { id := "3.n15", modalidad := .prohibicion,
    texto := "la reserva de su puesto de trabajo se extenderá hasta un máximo de quince meses cuando se trate de una familia numerosa de categoría general",
    supuesto := fun s => s.familiaNumerosa && !s.categoriaEspecial && s.enExcedencia,
    conducta := fun s => s.mesesReserva > 15 },
  { id := "3.n16", modalidad := .prohibicion,
    texto := "hasta un máximo de dieciocho meses si se trata de categoría especial",
    supuesto := fun s => s.familiaNumerosa && s.categoriaEspecial && s.enExcedencia,
    conducta := fun s => s.mesesReserva > 18 },
  { id := "3.n17", modalidad := .prohibicion,
    texto := "la reserva de puesto de trabajo se extenderá hasta un máximo de dieciocho meses",
    supuesto := fun s => s.mismaDuracionRegimenOtroProgenitor && s.enExcedencia,
    conducta := fun s => s.mesesReserva > 18 },
  -- NO FORMALIZADO: «En el ejercicio de este derecho se tendrá en cuenta el fomento de la
  -- corresponsabilidad entre mujeres y hombres y, asimismo, evitar la perpetuación de roles y
  -- estereotipos de género» es una cláusula programática, no una regla deóntica decidible.
  -- a4
  { id := "4.n1", modalidad := .permiso, destinatario := "los trabajadores",
    texto := "podrán solicitar su paso a la situación de excedencia en la empresa los trabajadores que ejerzan funciones sindicales de ámbito provincial o superior mientras dure el ejercicio de su cargo representativo",
    supuesto := fun s => s.funcionesSindicales,
    conducta := fun s => s.excedenciaSindicalSolicitada },
  -- a5
  { id := "5.n1", modalidad := .derecho, destinatario := "El trabajador",
    texto := "conserva solo un derecho preferente al reingreso en las vacantes de igual o similar categoría a la suya que hubiera o se produjeran en la empresa",
    supuesto := fun s => s.enExcedenciaVoluntaria,
    conducta := fun s => s.reingresoPreferente && (!L.igualOSimilar || s.vacantesIgualOSimilar) },
  -- a6
  { id := "6.n1", modalidad := .permiso,
    texto := "La situación de excedencia podrá extenderse a otros supuestos colectivamente acordados, con el régimen y los efectos que allí se prevean",
    supuesto := fun _ => L.supuestosAcordados,
    conducta := fun s => s.excedenciaColectiva }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- a1: excedencia forzosa con conservación del puesto y cómputo de antigüedad: conforme. -/
example : veredictoConforme
    { excedenciaForzosa := true, conservacionPuesto := true, computoAntiguedad := true }
    = .robusto := by decide +kernel

/-- a1: excedencia forzosa sin conservación del puesto: infringe 1.n2 en toda lectura. -/
example : veredictoConforme
    { excedenciaForzosa := true, conservacionPuesto := false }
    = .contradictorio := by decide +kernel

/-- a1: cese en el cargo público sin solicitud de reingreso en el mes: infringe 1.n4. -/
example : veredictoConforme
    { ceseEnCargoPublico := true, reingresoSolicitado := false }
    = .contradictorio := by decide +kernel

/-- a2: antigüedad de un año y excedencia voluntaria de 6 meses: conforme. -/
example : veredictoConforme
    { antiguedadEmpresa := anio, excedenciaVoluntariaSolicitada := true, plazoExcedencia := 6 * mes }
    = .robusto := by decide +kernel

/-- a2: con un año de antigüedad pero sin reconocer la excedencia: infringe 2.n1. -/
example : veredictoConforme
    { antiguedadEmpresa := anio, excedenciaVoluntariaSolicitada := false }
    = .contradictorio := by decide +kernel

/-- a2: segunda excedencia voluntaria sin que hayan transcurrido cuatro años: infringe 2.n4. -/
example : veredictoConforme
    { antiguedadEmpresa := anio, excedenciaAnterior := true, excedenciaVoluntariaSolicitada := true,
      hanTranscurridoCuatroAnios := false, plazoExcedencia := 6 * mes }
    = .contradictorio := by decide +kernel

/-- a3: cuidado de un hijo sin conceder la excedencia: infringe 3.n1. -/
example : veredictoConforme
    { cuidadoHijo := true, excedenciaHijoConcedida := false }
    = .contradictorio := by decide +kernel

/-- a3: excedencia familiar de 3 años: la prohibición de 3.n4 cede si el convenio fija duración
mayor (3.n5); el veredicto depende de la lectura. -/
example : veredictoConforme
    { cuidadoFamiliar := true, familiarNoPuedeValerse := true, familiarSinActividadRetribuida := true,
      excedenciaFamiliarConcedida := true, duracionExcedenciaFamiliar := 3 * anio }
    = .interpretativo := by decide +kernel

/-- a3: nuevo sujeto causante: se produce el efecto 3.n8 (fin de la excedencia anterior). -/
example : veredictoEfecto "3.n8"
    { nuevoSujetoCausante := true, finExcedenciaAnterior := true }
    = .robusto := by decide +kernel

/-- a4: funciones sindicales y solicitud de excedencia: el permiso no infringe. -/
example : veredictoConforme
    { funcionesSindicales := true, excedenciaSindicalSolicitada := true }
    = .robusto := by decide +kernel

/-- a4: funciones sindicales sin solicitud: el permiso tampoco infringe. -/
example : veredictoConforme
    { funcionesSindicales := true, excedenciaSindicalSolicitada := false }
    = .robusto := by decide +kernel

/-- a4: sin funciones sindicales: conforme. -/
example : veredictoConforme { funcionesSindicales := false } = .robusto := by decide +kernel

/-- a5: excedencia voluntaria con reingreso preferente en vacantes igual o similares: conforme. -/
example : veredictoConforme
    { enExcedenciaVoluntaria := true, reingresoPreferente := true, vacantesIgualOSimilar := true }
    = .robusto := by decide +kernel

/-- a5: excedencia voluntaria sin reingreso preferente: infringe 5.n1. -/
example : veredictoConforme
    { enExcedenciaVoluntaria := true, reingresoPreferente := false }
    = .contradictorio := by decide +kernel

/-- a5: reingreso preferente pero en vacantes no iguales ni similares: depende de si se lee
«igual o similar categoría» ampliativamente. -/
example : veredictoConforme
    { enExcedenciaVoluntaria := true, reingresoPreferente := true, vacantesIgualOSimilar := false }
    = .interpretativo := by decide +kernel

/-- a6: excedencia colectiva: el permiso no infringe. -/
example : veredictoConforme { excedenciaColectiva := true } = .robusto := by decide +kernel

/-- a6: sin excedencia colectiva: conforme. -/
example : veredictoConforme { excedenciaColectiva := false } = .robusto := by decide +kernel

/-- a6: situación por defecto: conforme. -/
example : veredictoConforme { } = .robusto := by decide +kernel

end ET.A46
