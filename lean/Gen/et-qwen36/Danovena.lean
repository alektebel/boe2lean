import LexBOE
/-!
# ET disposición adicional novena — Comisión Consultiva Nacional de Convenios Colectivos

Modelado:
* El artículo es mayormente institucional; la única norma deóntica propiamente dicha es el
  permiso del apartado 5. Los apartados 1 a 4 se modelan como efectos o definiciones.
* Términos abiertos: «las organizaciones empresariales y sindicales más representativas»
  (a1, a4), «las medidas de apoyo que se establezcan en las normas de desarrollo
  reglamentario» (a4) y «órgano tripartito equivalente» (a5).
* Referencias a otros preceptos (art. 82.3, 92, desarrollo reglamentario, Ministerio) no se
  formalizan; se comentan.
-/

namespace ET.Danovena
open LexBOE

/-- Hechos de una situación relativa a la Comisión Consultiva Nacional de Convenios
Colectivos. -/
structure Caso where
  comisionExiste : Bool := true
  -- a2
  reglamentoVigente : Bool := false
  -- a3
  comisionActua : Bool := false
  -- a4
  desarrolloFunciones : Bool := false
  consultaPrevia : Bool := false
  consultaRepresentativas : Bool := false
  apoyo : Bool := false
  apoyoReglamentario : Bool := false
  refuerzo : Bool := false
  -- a5
  comunidadSinConvenio : Bool := false
  organosTripartitos : Bool := false
  organosEquivalentes : Bool := false
  solicitudPresentada : Bool := false
  inaplicacionAfectaCentros : Bool := false
  comisionConoce : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición relevante. -/
structure Lectura where
  /-- a1 y a4 «las organizaciones empresariales y sindicales más representativas»: ¿la consulta
  previa debe dirigirse a las que reúnan la condición legal de «más representativas» (true) o
  basta cualquier organización representativa (false)? -/
  masRepresentativas : Bool
  /-- a4 «de acuerdo con las medidas de apoyo que se establezcan en las normas de desarrollo
  reglamentario»: ¿el refuerzo exige medidas de apoyo establecidas reglamentariamente (true) o
  basta cualquier medida de apoyo (false)? -/
  medidasReglamentarias : Bool
  /-- a5 «un órgano tripartito equivalente»: ¿el presupuesto es la falta de órganos tripartitos
  cualesquiera (true) o la falta de órganos equivalentes a la Comisión (false)? -/
  organoEquivalente : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].map fun c => ⟨a, b, c⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1: funciones de la Comisión
  { id := "1.n1", modalidad := .efecto,
    destinatario := "La Comisión Consultiva Nacional de Convenios Colectivos",
    texto := "El asesoramiento y consulta sobre el ámbito funcional de los convenios colectivos y sobre el convenio colectivo de aplicación a una empresa, así como la consulta en el supuesto de extensión de un convenio colectivo regulado en el artículo 92.",
    supuesto := fun s => s.comisionExiste, conducta := fun _ => true },
  -- ref: ET art. 92
  { id := "1.n2", modalidad := .efecto,
    destinatario := "La Comisión Consultiva Nacional de Convenios Colectivos",
    texto := "El estudio, información y elaboración de documentación sobre la negociación colectiva, así como la difusión de la misma mediante el Observatorio de la Negociación Colectiva.",
    supuesto := fun s => s.comisionExiste, conducta := fun _ => true },
  { id := "1.n3", modalidad := .efecto,
    destinatario := "La Comisión Consultiva Nacional de Convenios Colectivos",
    texto := "La intervención en los procedimientos de solución de discrepancias en los casos de desacuerdo en el periodo de consultas para la inaplicación de las condiciones de trabajo establecidas en los convenios colectivos de acuerdo con el artículo 82.3.",
    supuesto := fun s => s.comisionExiste, conducta := fun _ => true },
  -- ref: ET art. 82.3
  -- a2
  { id := "2.n1", modalidad := .efecto,
    texto := "Reglamentariamente se establecerá la composición y organización de la Comisión Consultiva Nacional de Convenios Colectivos, así como sus procedimientos de actuación.",
    supuesto := fun _ => true, conducta := fun s => s.reglamentoVigente },
  -- ref: desarrollo reglamentario
  -- a3
  { id := "3.n1", modalidad := .definicion,
    texto := "El funcionamiento y las decisiones de la Comisión Consultiva Nacional de Convenios Colectivos se entenderán siempre sin perjuicio de las atribuciones que correspondan a la jurisdicción y a la autoridad laboral en los términos establecidos por las leyes.",
    supuesto := fun s => s.comisionActua, conducta := fun _ => true },
  -- ref: leyes (jurisdicción y autoridad laboral)
  -- a4
  { id := "4.n1", modalidad := .efecto, destinatario := "la Dirección General de Empleo",
    texto := "la Comisión Consultiva Nacional de Convenios Colectivos será reforzada en sus actuaciones por la Dirección General de Empleo de acuerdo con las medidas de apoyo que se establezcan en las normas de desarrollo reglamentario, previa consulta con las organizaciones sindicales y empresariales más representativas.",
    supuesto := fun s => s.desarrolloFunciones &&
      (if L.masRepresentativas then s.consultaRepresentativas else s.consultaPrevia) &&
      (if L.medidasReglamentarias then s.apoyoReglamentario else s.apoyo),
    conducta := fun s => s.refuerzo },
  -- ref: normas de desarrollo reglamentario
  -- a5
  { id := "5.n1", modalidad := .permiso,
    destinatario := "la Comisión Consultiva Nacional de Convenios Colectivos",
    texto := "podrá, subsidiariamente y en tanto en cuanto no se constituyan y estén en funcionamiento dichos órganos tripartitos equivalentes, conocer de las solicitudes presentadas por las empresas y los representantes legales de los trabajadores para dar solución a las discrepancias surgidas por falta de acuerdo sobre la inaplicación de las condiciones de trabajo, presentes en el convenio colectivo de aplicación",
    supuesto := fun s => s.comunidadSinConvenio &&
      (if L.organoEquivalente then !s.organosTripartitos else !s.organosEquivalentes) &&
      s.solicitudPresentada && s.inaplicacionAfectaCentros,
    conducta := fun s => s.comisionConoce }
  -- ref: Ministerio de Empleo y Seguridad Social, convenio de colaboración
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

/-! ## Casos de prueba -/

-- Apartado 1
example : veredictoEfecto "1.n1" { comisionExiste := true } = .robusto := by decide +kernel
example : veredictoEfecto "1.n2" { comisionExiste := true } = .robusto := by decide +kernel
example : veredictoEfecto "1.n3" { comisionExiste := false } = .contradictorio := by decide +kernel

-- Apartado 2
example : veredictoEfecto "2.n1" { reglamentoVigente := true } = .robusto := by decide +kernel
example : veredictoEfecto "2.n1" { reglamentoVigente := false } = .contradictorio := by decide +kernel
example : veredictoAplica "2.n1" { reglamentoVigente := true } = .robusto := by decide +kernel

-- Apartado 3
example : veredictoAplica "3.n1" { comisionActua := true } = .robusto := by decide +kernel
example : veredictoAplica "3.n1" { comisionActua := false } = .contradictorio := by decide +kernel
example : veredictoConforme { comisionActua := true } = .robusto := by decide +kernel

-- Apartado 4
example : veredictoEfecto "4.n1"
    { desarrolloFunciones := true, consultaPrevia := true, consultaRepresentativas := true,
      apoyo := true, apoyoReglamentario := true, refuerzo := true } = .robusto := by decide +kernel

example : veredictoEfecto "4.n1"
    { desarrolloFunciones := true, consultaPrevia := true, consultaRepresentativas := false,
      apoyo := true, apoyoReglamentario := false, refuerzo := true } = .interpretativo := by decide +kernel

example : veredictoEfecto "4.n1" { refuerzo := false } = .contradictorio := by decide +kernel

-- Apartado 5
example : veredictoAplica "5.n1"
    { comunidadSinConvenio := true, organosTripartitos := false, organosEquivalentes := false,
      solicitudPresentada := true, inaplicacionAfectaCentros := true } = .robusto := by decide +kernel

example : veredictoAplica "5.n1"
    { comunidadSinConvenio := true, organosTripartitos := true, organosEquivalentes := false,
      solicitudPresentada := true, inaplicacionAfectaCentros := true } = .interpretativo := by decide +kernel

example : veredictoAplica "5.n1" { solicitudPresentada := false } = .contradictorio := by decide +kernel

end ET.Danovena
