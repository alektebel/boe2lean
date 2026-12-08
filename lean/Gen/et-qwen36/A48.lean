import LexBOE
/-!
# ET art. 48 — Suspensión con reserva de puesto de trabajo

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* Sólo se formalizan las reglas deónticas principales de cada apartado; las frases
  puramente descriptorias, las remisiones reglamentarias y las reglas de distribución
  interna de semanas se omiten (ver `-- NO FORMALIZADO` más abajo).
-/

namespace ET.A48
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de suspensión con reserva de puesto. -/
structure Caso where
  -- a1
  causasCesadas : Bool := false
  supuesto451 : Bool := false
  letrasAB : Bool := false
  reincorporado : Bool := false
  seEstaALoPactado : Bool := false
  -- a2
  ipDeclarada : Bool := false
  suspensionSubsiste : Bool := false
  sup491n : Bool := false
  ajustesResueltos : Bool := false
  -- a3
  suspensionCargoPublico : Bool := false
  cesacionCargo : Bool := false
  reincorporadoCargo : Bool := false
  diasReincorporacion : Nat := 0
  -- a4
  nacimiento : Bool := false
  monoparentalidad : Bool := false
  semanasNacimiento : Nat := 0
  hospitalizacionSieteDias : Bool := false
  diasHospitalizado : Nat := 0
  seisSemanasObligatorias : Bool := false
  transfiereEjercicio : Bool := false
  -- a5
  adopcion : Bool := false
  semanasAdopcion : Nat := 0
  seisSemanasAdopcion : Bool := false
  transfiereEjercicio5 : Bool := false
  mismoMenorVarios : Bool := false
  -- a6
  discapacidadHijo : Bool := false
  ampliacionAplicada : Bool := false
  hijoMultiple : Bool := false
  ampliacionMultiple : Bool := false
  unicaProgenitora : Bool := false
  ampliacionesCompletas : Bool := false
  -- a7
  riesgoEmbarazoLactancia : Bool := false
  finSuspension : Bool := false
  inicioParto : Bool := false
  lactanteNueveMeses : Bool := false
  desapareceImposibilidad : Bool := false
  puestoCompatible : Bool := false
  -- a8
  sup451n : Bool := false
  duracionInicial : Nat := 0
  tutelaRequiereContinuidad : Bool := false
  juezProrroga : Bool := false
  mesesProrrogas : Nat := 0
  -- a9
  suspension4a8 : Bool := false
  mejoraExistente : Bool := false
  beneficiadoMejora : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición relevante. -/
structure Lectura where
  /-- a2 «a juicio del órgano de calificación, la situación de incapacidad del trabajador
  vaya a ser previsiblemente objeto de revisión por mejoría que permita su reincorporación». -/
  revisionPrevisible : Bool
  /-- a2 «durante el tiempo en que se resuelven los ajustes razonables». -/
  ajustesRazonables : Bool
  /-- a7 «o a otro compatible con su estado». -/
  compatibleEstado : Bool
  /-- a4/a5 «por razones fundadas y objetivas, debidamente motivadas por escrito». -/
  razonesFundadas : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  -- ref: ET art. 45.1
  { id := "1.n1", modalidad := .derecho, destinatario := "el trabajador",
    texto := "tendrá derecho a la reincorporación al puesto de trabajo reservado",
    supuesto := fun s => s.causasCesadas && s.supuesto451 && !s.letrasAB,
    conducta := fun s => s.reincorporado },
  { id := "1.n2", modalidad := .efecto, excepcionDe := ["1.n1"],
    texto := "excepto en los señalados en las letras a) y b), en que se estará a lo pactado",
    supuesto := fun s => s.causasCesadas && s.letrasAB,
    conducta := fun s => s.seEstaALoPactado },
  -- a2
  -- ref: ET art. 49.1
  { id := "2.n1", modalidad := .efecto,
    texto := "subsistirá la suspensión de la relación laboral, con reserva de puesto de trabajo, durante un periodo de dos años",
    supuesto := fun s => s.ipDeclarada && L.revisionPrevisible,
    conducta := fun s => s.suspensionSubsiste },
  { id := "2.n2", modalidad := .definicion,
    texto := "se considerará también que subsiste la suspensión de la relación laboral, con reserva del puesto de trabajo",
    supuesto := fun s => s.sup491n,
    conducta := fun s => s.ajustesResueltos },
  -- a3
  { id := "3.n1", modalidad := .obligacion, destinatario := "el trabajador",
    texto := "el trabajador deberá reincorporarse en el plazo máximo de treinta días naturales",
    supuesto := fun s => s.suspensionCargoPublico && s.cesacionCargo,
    conducta := fun s => s.reincorporadoCargo && s.diasReincorporacion ≤ 30 },
  -- a4
  { id := "4.n1", modalidad := .efecto,
    texto := "suspenderá el contrato de trabajo de la madre biológica y el del progenitor distinto de la madre biológica durante veinte semanas",
    supuesto := fun s => s.nacimiento && !s.monoparentalidad,
    conducta := fun s => s.semanasNacimiento == 20 },
  { id := "4.n2", modalidad := .efecto,
    texto := "el periodo de suspensión será de treinta y cuatro semanas",
    supuesto := fun s => s.nacimiento && s.monoparentalidad,
    conducta := fun s => s.semanasNacimiento == 34 },
  { id := "4.n5", modalidad := .prohibicion,
    texto := "con un máximo de trece semanas adicionales",
    supuesto := fun s => s.hospitalizacionSieteDias,
    conducta := fun s => s.diasHospitalizado > 91 },
  { id := "4.n9", modalidad := .obligacion, destinatario := "la persona trabajadora",
    texto := "Seis semanas ininterrumpidas inmediatamente posteriores al parto serán obligatorias y habrán de disfrutarse a jornada completa",
    supuesto := fun s => s.nacimiento,
    conducta := fun s => s.seisSemanasObligatorias },
  { id := "4.n14", modalidad := .prohibicion, destinatario := "la persona trabajadora",
    texto := "sin que pueda transferirse su ejercicio al otro progenitor",
    supuesto := fun s => s.transfiereEjercicio,
    conducta := fun s => s.transfiereEjercicio },
  -- NO FORMALIZADO: a4 letras b) y c) (distribución de once/tres semanas), a4 n3 (cómputo
  -- desde el alta hospitalaria), a4 n6/n7 (fallecimiento del hijo), a4 n8 (fallecimiento de
  -- progenitor), a4 n15/n16/n17 (jornada parcial, comunicación, límite simultáneo) y a4 n18
  -- (definición de madre biológica): son permisos/obligaciones de distribución o remisiones
  -- reglamentarias que no alteran los veredictos de los casos de prueba.
  -- a5
  { id := "5.n1", modalidad := .efecto,
    texto := "la suspensión tendrá una duración de veinte semanas para cada adoptante, guardador o acogedor",
    supuesto := fun s => s.adopcion && !s.monoparentalidad,
    conducta := fun s => s.semanasAdopcion == 20 },
  { id := "5.n2", modalidad := .efecto,
    texto := "el periodo de suspensión será de treinta y cuatro semanas",
    supuesto := fun s => s.adopcion && s.monoparentalidad,
    conducta := fun s => s.semanasAdopcion == 34 },
  { id := "5.n7", modalidad := .obligacion,
    texto := "Seis semanas deberán disfrutarse a jornada completa de forma obligatoria e ininterrumpida",
    supuesto := fun s => s.adopcion,
    conducta := fun s => s.seisSemanasAdopcion },
  { id := "5.n10", modalidad := .prohibicion,
    texto := "En ningún caso un mismo menor dará derecho a varios periodos de suspensión en la misma persona trabajadora",
    supuesto := fun s => s.mismoMenorVarios,
    conducta := fun s => s.mismoMenorVarios },
  { id := "5.n13", modalidad := .prohibicion, destinatario := "la persona trabajadora",
    texto := "sin que pueda transferirse su ejercicio al otro adoptante, guardador con fines de adopción o acogedor",
    supuesto := fun s => s.transfiereEjercicio5,
    conducta := fun s => s.transfiereEjercicio5 },
  -- NO FORMALIZADO: a5 n3/n4 (fallecimiento del menor), a5 n5 (fallecimiento de adoptante),
  -- a5 n8/n9 (distribución b) y c)), a5 n11 (adopción internacional), a5 n14/n15/n16
  -- (jornada parcial, comunicación, límite simultáneo): permisos/obligaciones de distribución.
  -- a6
  { id := "6.n1", modalidad := .efecto,
    texto := "la suspensión del contrato a que se refieren los apartados 4 y 5 tendrá una duración adicional de dos semanas",
    supuesto := fun s => s.discapacidadHijo,
    conducta := fun s => s.ampliacionAplicada },
  { id := "6.n2", modalidad := .efecto,
    texto := "Igual ampliación procederá",
    supuesto := fun s => s.hijoMultiple,
    conducta := fun s => s.ampliacionMultiple },
  { id := "6.n3", modalidad := .permiso, destinatario := "una única persona progenitora",
    texto := "esta podrá disfrutar de las ampliaciones completas previstas en este apartado para el caso de familias con dos personas progenitoras",
    supuesto := fun s => s.unicaProgenitora,
    conducta := fun s => s.ampliacionesCompletas },
  -- a7
  -- ref: Ley 31/1995 art. 26
  { id := "7.n1", modalidad := .efecto,
    texto := "la suspensión del contrato finalizará el día en que se inicie la suspensión del contrato por parto o el lactante cumpla nueve meses",
    supuesto := fun s => s.riesgoEmbarazoLactancia && (s.inicioParto || s.lactanteNueveMeses),
    conducta := fun s => s.finSuspension },
  { id := "7.n2", modalidad := .efecto,
    texto := "cuando desaparezca la imposibilidad de la trabajadora de reincorporarse a su puesto anterior o a otro compatible con su estado",
    supuesto := fun s => s.riesgoEmbarazoLactancia && s.desapareceImposibilidad && L.compatibleEstado,
    conducta := fun s => s.finSuspension },
  -- a8
  -- ref: ET art. 45.1.n)
  { id := "8.n1", modalidad := .prohibicion,
    texto := "el periodo de suspensión tendrá una duración inicial que no podrá exceder de seis meses",
    supuesto := fun s => s.sup451n,
    conducta := fun s => s.duracionInicial > 6 * mes },
  { id := "8.n2", modalidad := .permiso, excepcionDe := ["8.n1"],
    texto := "salvo que de las actuaciones de tutela judicial resultase que la efectividad del derecho de protección de la víctima requiriese la continuidad de la suspensión",
    supuesto := fun s => s.tutelaRequiereContinuidad,
    conducta := fun s => s.duracionInicial > 6 * mes },
  { id := "8.n3", modalidad := .permiso, destinatario := "el juez",
    texto := "el juez podrá prorrogar la suspensión por periodos de tres meses, con un máximo de dieciocho meses",
    supuesto := fun s => s.juezProrroga,
    conducta := fun s => s.mesesProrrogas * mes ≤ 18 * mes },
  -- a9
  { id := "9.n1", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "se beneficiarán de cualquier mejora en las condiciones de trabajo a la que hubieran podido tener derecho",
    supuesto := fun s => s.suspension4a8 && s.mejoraExistente,
    conducta := fun s => s.beneficiadoMejora }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

-- a1
example : veredictoConforme { causasCesadas := true, supuesto451 := true, reincorporado := true } = .robusto := by decide +kernel
example : veredictoConforme { causasCesadas := true, supuesto451 := true, reincorporado := false } = .contradictorio := by decide +kernel
example : veredictoEfecto "1.n2" { causasCesadas := true, letrasAB := true, seEstaALoPactado := true } = .robusto := by decide +kernel

-- a2
example : veredictoEfecto "2.n1" { ipDeclarada := true, suspensionSubsiste := true } = .interpretativo := by decide +kernel
example : veredictoConforme { ipDeclarada := true, suspensionSubsiste := false } = .robusto := by decide +kernel
example : veredictoEfecto "2.n1" { ipDeclarada := false, suspensionSubsiste := true } = .contradictorio := by decide +kernel

-- a3
example : veredictoConforme { suspensionCargoPublico := true, cesacionCargo := true, reincorporadoCargo := true, diasReincorporacion := 30 } = .robusto := by decide +kernel
example : veredictoConforme { suspensionCargoPublico := true, cesacionCargo := true, reincorporadoCargo := true, diasReincorporacion := 31 } = .contradictorio := by decide +kernel
example : veredictoConforme { suspensionCargoPublico := false } = .robusto := by decide +kernel

-- a4
example : veredictoEfecto "4.n1" { nacimiento := true, semanasNacimiento := 20 } = .robusto := by decide +kernel
example : veredictoEfecto "4.n2" { nacimiento := true, monoparentalidad := true, semanasNacimiento := 34 } = .robusto := by decide +kernel
example : veredictoConforme { hospitalizacionSieteDias := true, diasHospitalizado := 92 } = .contradictorio := by decide +kernel

-- a5
example : veredictoEfecto "5.n1" { adopcion := true, semanasAdopcion := 20 } = .robusto := by decide +kernel
example : veredictoConforme { adopcion := true, semanasAdopcion := 20, seisSemanasAdopcion := true } = .robusto := by decide +kernel
example : veredictoConforme { mismoMenorVarios := true } = .contradictorio := by decide +kernel

-- a6
example : veredictoEfecto "6.n1" { discapacidadHijo := true, ampliacionAplicada := true } = .robusto := by decide +kernel
example : veredictoEfecto "6.n2" { hijoMultiple := true, ampliacionMultiple := true } = .robusto := by decide +kernel
example : veredictoEfecto "6.n1" { discapacidadHijo := true, ampliacionAplicada := false } = .contradictorio := by decide +kernel

-- a7
example : veredictoEfecto "7.n2" { riesgoEmbarazoLactancia := true, desapareceImposibilidad := true, finSuspension := true } = .interpretativo := by decide +kernel
example : veredictoConforme { riesgoEmbarazoLactancia := true, inicioParto := true, finSuspension := true } = .robusto := by decide +kernel
example : veredictoEfecto "7.n1" { riesgoEmbarazoLactancia := true, lactanteNueveMeses := true, finSuspension := false } = .contradictorio := by decide +kernel

-- a8
example : veredictoConforme { sup451n := true, duracionInicial := 180 } = .robusto := by decide +kernel
example : veredictoConforme { sup451n := true, duracionInicial := 181 } = .contradictorio := by decide +kernel
example : veredictoConforme { sup451n := true, duracionInicial := 181, tutelaRequiereContinuidad := true } = .robusto := by decide +kernel

-- a9
example : veredictoConforme { suspension4a8 := true, mejoraExistente := true, beneficiadoMejora := true } = .robusto := by decide +kernel
example : veredictoConforme { suspension4a8 := true, mejoraExistente := true, beneficiadoMejora := false } = .contradictorio := by decide +kernel
example : veredictoConforme { suspension4a8 := false } = .robusto := by decide +kernel

end ET.A48
