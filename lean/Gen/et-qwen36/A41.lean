import LexBOE
/-!
# ET art. 41 — Modificaciones sustanciales de condiciones de trabajo

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* La indemnización del art. 41.3 se expresa en días de salario (20 por año, tope 9 meses).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Se omiten reglas de remisión pura (41.6 → art. 82.3; 41.7 → art. 40) y detalles
  operativos del periodo de consultas (composición de comisiones por centro) que no
  generan obligación/prohibición decidible sobre hechos del `Caso`.
-/

namespace ET.A41
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de modificación sustancial de condiciones de trabajo. -/
structure Caso where
  -- 41.1
  modificacionSustancial : Bool := true
  acuerdaModificacion : Bool := true
  afectaJornada : Bool := false
  afectaHorario : Bool := false
  afectaTurnos : Bool := false
  afectaRemuneracion : Bool := false
  afectaSistemaTrabajo : Bool := false
  afectaFunciones : Bool := false
  funcionesExcedeMovilidad : Bool := false
  -- 41.2
  afectaCondicionesContrato : Bool := false
  trabajadoresAfectados : Nat := 0
  plantilla : Nat := 100
  diasPeriodo : Nat := 90
  -- 41.3
  notificado : Bool := false
  antelacionDias : Nat := 0
  perjudicado : Bool := false
  rescinde : Bool := false
  indemnizacionAbonada : Nat := 0
  antiguedadDias : Nat := 0
  disconforme : Bool := false
  impugna : Bool := false
  repuesto : Bool := false
  modificacionSucesiva : Bool := false
  periodosSucesivosInferiores : Bool := false
  objetoEludir : Bool := false
  -- 41.4
  periodoConsultas : Bool := false
  duracionConsultas : Nat := 0
  procedimientoEspecificoConvenio : Bool := false
  comisionUnica : Bool := true
  miembrosComision : Nat := 0
  seccionesAcuerdan : Bool := false
  representacionMayoritaria : Bool := false
  seccionesIntervienen : Bool := false
  representanATodos : Bool := false
  negociacionRealizada : Bool := false
  finalizaConAcuerdo : Bool := false
  acuerdoConformeMayoria : Bool := false
  impugnaAcuerdo : Bool := false
  motivoLegitimo : Bool := false
  -- 41.5
  consultasSinAcuerdo : Bool := false
  notificaColectiva : Bool := false
  efectosEnSieteDias : Bool := false
  reclamarConflictoColectivo : Bool := false
  paralizaAcciones : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- 41.1 «cuando existan probadas razones económicas, técnicas, organizativas o de producción» -/
  razonesProbadas : Bool
  /-- 41.3 «sin que concurran causas nuevas que justifiquen tal actuación» -/
  causasNuevasJustifican : Bool
  /-- 41.3 «La sentencia declarará la modificación justificada o injustificada» -/
  justificada : Bool
  /-- 41.4 «las partes deberán negociar de buena fe» -/
  buenaFe : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

/-- Umbral de trabajadores para considerar la modificación colectiva (41.2). -/
def umbralColectivo (s : Caso) : Nat :=
  if s.plantilla < 100 then 10
  else if s.plantilla ≤ 300 then proporcional s.plantilla 10 100
  else 30

def esColectiva (s : Caso) : Bool :=
  s.diasPeriodo ≤ 90 && s.trabajadoresAfectados ≥ umbralColectivo s

def esIndividual (s : Caso) : Bool :=
  s.diasPeriodo ≤ 90 && s.trabajadoresAfectados < umbralColectivo s

/-- Materias de las letras a), b), c), d) y f) del 41.1 que dan derecho a indemnización. -/
def materiasIndemnizatorias (s : Caso) : Bool :=
  s.afectaJornada || s.afectaHorario || s.afectaTurnos || s.afectaRemuneracion || s.afectaFunciones

/-- Indemnización en días de salario: 20 por año, prorrateo por meses, tope 9 meses. -/
def indemnizacion (s : Caso) : Nat :=
  let meses := s.antiguedadDias / mes
  min (20 * meses / 12) (9 * 20)

def normas (L : Lectura) : Normas Caso := [
  -- 41.1
  { id := "1.n1", modalidad := .permiso, destinatario := "La dirección de la empresa",
    texto := "La dirección de la empresa podrá acordar modificaciones sustanciales de las condiciones de trabajo cuando existan probadas razones económicas, técnicas, organizativas o de producción",
    supuesto := fun s => s.modificacionSustancial && L.razonesProbadas,
    conducta := fun s => s.acuerdaModificacion },
  { id := "1.n2", modalidad := .definicion,
    texto := "Tendrán la consideración de modificaciones sustanciales de las condiciones de trabajo, entre otras, las que afecten a las siguientes materias",
    supuesto := fun s => s.modificacionSustancial &&
      (s.afectaJornada || s.afectaHorario || s.afectaTurnos || s.afectaRemuneracion ||
       s.afectaSistemaTrabajo || s.afectaFunciones),
    conducta := fun _ => true },
  -- ref: ET art. 39 (movilidad funcional)
  { id := "1.n3", modalidad := .definicion,
    texto := "Funciones, cuando excedan de los límites que para la movilidad funcional prevé el artículo 39",
    supuesto := fun s => s.modificacionSustancial && s.afectaFunciones && s.funcionesExcedeMovilidad,
    conducta := fun _ => true },
  -- 41.2
  { id := "2.n1", modalidad := .permiso,
    texto := "Las modificaciones sustanciales de las condiciones de trabajo podrán afectar a las condiciones reconocidas a los trabajadores en el contrato de trabajo",
    supuesto := fun s => s.modificacionSustancial,
    conducta := fun s => s.afectaCondicionesContrato },
  { id := "2.n2", modalidad := .definicion,
    texto := "Se considera de carácter colectivo la modificación que, en un periodo de noventa días, afecte al menos a",
    supuesto := fun s => esColectiva s, conducta := fun _ => true },
  { id := "2.n3", modalidad := .definicion,
    texto := "Se considera de carácter individual la modificación que, en el periodo de referencia establecido, no alcance los umbrales señalados para las modificaciones colectivas",
    supuesto := fun s => esIndividual s, conducta := fun _ => true },
  -- 41.3
  { id := "3.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "deberá ser notificada por el empresario al trabajador afectado y a sus representantes legales con una antelación mínima de quince días a la fecha de su efectividad",
    supuesto := fun s => esIndividual s,
    conducta := fun s => s.notificado && s.antelacionDias ≥ 15 },
  { id := "3.n2", modalidad := .permiso, destinatario := "el trabajador",
    texto := "tendrá derecho a rescindir su contrato",
    supuesto := fun s => materiasIndemnizatorias s && s.perjudicado,
    conducta := fun s => s.rescinde },
  { id := "3.n3", modalidad := .obligacion, destinatario := "el empresario",
    texto := "percibir una indemnización de veinte días de salario por año de servicio prorrateándose por meses los periodos inferiores a un año y con un máximo de nueve meses",
    supuesto := fun s => materiasIndemnizatorias s && s.perjudicado && s.rescinde,
    conducta := fun s => s.indemnizacionAbonada ≥ indemnizacion s },
  { id := "3.n4", modalidad := .permiso, destinatario := "el trabajador",
    texto := "podrá impugnarla ante la jurisdicción social",
    supuesto := fun s => !s.rescinde && s.disconforme,
    conducta := fun s => s.impugna },
  { id := "3.n5", modalidad := .efecto, destinatario := "el trabajador",
    texto := "reconocerá el derecho del trabajador a ser repuesto en sus anteriores condiciones",
    supuesto := fun s => s.impugna && !L.justificada,
    conducta := fun s => s.repuesto },
  { id := "3.n6", modalidad := .nulidad,
    texto := "dichas nuevas modificaciones se considerarán efectuadas en fraude de ley y serán declaradas nulas y sin efecto",
    supuesto := fun s => s.modificacionSucesiva && s.periodosSucesivosInferiores &&
      s.objetoEludir && !L.causasNuevasJustifican,
    conducta := fun _ => true },
  -- 41.4
  { id := "4.n1", modalidad := .obligacion,
    texto := "la decisión de modificación sustancial de condiciones de trabajo de carácter colectivo deberá ir precedida de un periodo de consultas con los representantes legales de los trabajadores",
    supuesto := fun s => esColectiva s,
    conducta := fun s => s.periodoConsultas },
  -- «Sin perjuicio de …» excepciona explícitamente 4.n1
  { id := "4.n2", modalidad := .efecto, excepcionDe := ["4.n1"],
    texto := "Sin perjuicio de los procedimientos específicos que puedan establecerse en la negociación colectiva",
    supuesto := fun s => s.procedimientoEspecificoConvenio, conducta := fun _ => true },
  { id := "4.n3", modalidad := .prohibicion,
    texto := "de duración no superior a quince días",
    supuesto := fun s => s.periodoConsultas,
    conducta := fun s => s.duracionConsultas > 15 },
  { id := "4.n4", modalidad := .obligacion,
    texto := "La consulta se llevará a cabo en una única comisión negociadora",
    supuesto := fun s => esColectiva s, conducta := fun s => s.comisionUnica },
  { id := "4.n5", modalidad := .prohibicion,
    texto := "La comisión negociadora estará integrada por un máximo de trece miembros en representación de cada una de las partes",
    supuesto := fun s => esColectiva s,
    conducta := fun s => s.miembrosComision > 13 },
  { id := "4.n6", modalidad := .permiso, destinatario := "las secciones sindicales",
    texto := "La intervención como interlocutores ante la dirección de la empresa en el procedimiento de consultas corresponderá a las secciones sindicales cuando estas así lo acuerden",
    supuesto := fun s => s.seccionesAcuerdan && s.representacionMayoritaria,
    conducta := fun s => s.seccionesIntervienen },
  { id := "4.n7", modalidad := .obligacion, destinatario := "las secciones sindicales",
    texto := "en cuyo caso representarán a todos los trabajadores de los centros afectados",
    supuesto := fun s => s.seccionesIntervienen && s.representacionMayoritaria,
    conducta := fun s => s.representanATodos },
  { id := "4.n8", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes deberán negociar de buena fe, con vistas a la consecución de un acuerdo",
    supuesto := fun s => s.periodoConsultas,
    conducta := fun s => s.negociacionRealizada && L.buenaFe },
  { id := "4.n9", modalidad := .obligacion,
    texto := "Dicho acuerdo requerirá la conformidad de la mayoría de los representantes legales de los trabajadores",
    supuesto := fun s => s.finalizaConAcuerdo,
    conducta := fun s => s.acuerdoConformeMayoria },
  { id := "4.n10", modalidad := .prohibicion,
    texto := "solo podrá ser impugnado ante la jurisdicción social por la existencia de fraude, dolo, coacción o abuso de derecho en su conclusión",
    supuesto := fun s => s.finalizaConAcuerdo,
    conducta := fun s => s.impugnaAcuerdo && !s.motivoLegitimo },
  -- ref: ET art. 41.1 (causas justificativas)
  { id := "4.n11", modalidad := .efecto,
    texto := "se presumirá que concurren las causas justificativas a que alude el apartado 1",
    supuesto := fun s => s.finalizaConAcuerdo, conducta := fun _ => true },
  -- 41.5
  { id := "5.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "La decisión sobre la modificación colectiva de las condiciones de trabajo será notificada por el empresario a los trabajadores una vez finalizado el periodo de consultas sin acuerdo",
    supuesto := fun s => esColectiva s && s.consultasSinAcuerdo,
    conducta := fun s => s.notificaColectiva },
  { id := "5.n2", modalidad := .efecto,
    texto := "surtirá efectos en el plazo de los siete días siguientes a su notificación",
    supuesto := fun s => s.notificaColectiva,
    conducta := fun s => s.efectosEnSieteDias },
  { id := "5.n3", modalidad := .permiso,
    texto := "se podrá reclamar en conflicto colectivo",
    supuesto := fun s => esColectiva s,
    conducta := fun s => s.reclamarConflictoColectivo },
  { id := "5.n4", modalidad := .efecto,
    texto := "La interposición del conflicto paralizará la tramitación de las acciones individuales iniciadas hasta su resolución",
    supuesto := fun s => s.reclamarConflictoColectivo,
    conducta := fun s => s.paralizaAcciones }
]

-- NO FORMALIZADO: 41.6 remite al art. 82.3 ET (modificación de convenios del título III);
--   es una remisión pura, sin contenido propio decidible aquí.
-- NO FORMALIZADO: 41.7 remite a las normas específicas del art. 40 ET (traslados).
-- NO FORMALIZADO: las reglas de composición de la comisión representativa por número de
--   centros (41.4 b) 1.ª, 2.ª, 3.ª) dependen de hechos institucionales no capturados por
--   `Caso` y no generan obligación/prohibición sobre hechos decidibles.

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

-- Apartado 1
example : veredictoAplica "1.n1" { modificacionSustancial := true } = .interpretativo := by decide +kernel
example : veredictoAplica "1.n1" { modificacionSustancial := false } = .contradictorio := by decide +kernel
example : veredictoAplica "1.n2" { modificacionSustancial := true, afectaJornada := true } = .robusto := by decide +kernel

-- Apartado 2
example : veredictoAplica "2.n2" { trabajadoresAfectados := 10, plantilla := 50 } = .robusto := by decide +kernel
example : veredictoAplica "2.n3" { trabajadoresAfectados := 9, plantilla := 50 } = .robusto := by decide +kernel
example : veredictoAplica "2.n2" { trabajadoresAfectados := 9, plantilla := 50 } = .contradictorio := by decide +kernel

-- Apartado 3
example : veredictoConforme { trabajadoresAfectados := 5, plantilla := 50, notificado := false } = .contradictorio := by decide +kernel
example : veredictoConforme { trabajadoresAfectados := 5, plantilla := 50, notificado := true, antelacionDias := 15 } = .robusto := by decide +kernel
example : veredictoConforme { trabajadoresAfectados := 5, plantilla := 50, notificado := true, antelacionDias := 15, afectaJornada := true, perjudicado := true, rescinde := true, indemnizacionAbonada := 0, antiguedadDias := 120 } = .contradictorio := by decide +kernel
example : veredictoEfecto "3.n5" { impugna := true, repuesto := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "3.n6" { modificacionSucesiva := true, periodosSucesivosInferiores := true, objetoEludir := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "3.n6" { modificacionSucesiva := true, periodosSucesivosInferiores := true, objetoEludir := false } = .contradictorio := by decide +kernel

-- Apartado 4
example : veredictoConforme { trabajadoresAfectados := 10, plantilla := 50, periodoConsultas := false } = .contradictorio := by decide +kernel
example : veredictoConforme { trabajadoresAfectados := 10, plantilla := 50, periodoConsultas := true, duracionConsultas := 20, negociacionRealizada := true } = .contradictorio := by decide +kernel
example : veredictoConforme { trabajadoresAfectados := 10, plantilla := 50, periodoConsultas := true, negociacionRealizada := true, duracionConsultas := 10 } = .interpretativo := by decide +kernel
example : veredictoEfecto "4.n11" { finalizaConAcuerdo := true } = .robusto := by decide +kernel

-- Apartado 5
example : veredictoConforme { trabajadoresAfectados := 10, plantilla := 50, periodoConsultas := true, consultasSinAcuerdo := true, notificaColectiva := false } = .contradictorio := by decide +kernel
example : veredictoEfecto "5.n2" { notificaColectiva := true, efectosEnSieteDias := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n4" { reclamarConflictoColectivo := true, paralizaAcciones := false } = .contradictorio := by decide +kernel

end ET.A41
