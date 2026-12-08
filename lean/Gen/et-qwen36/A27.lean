import LexBOE
/-!
# ET art. 27 — Salario mínimo interprofesional

Modelado:
* Dinero en céntimos. «Mes» = 30 días (aproximación del formalizador); los meses del texto
  («revisión semestral», «prorrateo entre doce meses») aparecen como recuentos, no como
  duraciones en días.
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A27
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de salario mínimo interprofesional. -/
structure Caso where
  -- a27.1
  fijadoSMIAnual : Bool := false            -- el Gobierno fijó el SMI en el año
  consultaRealizada : Bool := false         -- se hizo la consulta previa
  indicePreciosConsiderado : Bool := true   -- criterio a)
  productividadConsiderada : Bool := true   -- criterio b)
  participacionRentaConsiderada : Bool := true -- criterio c)
  previsionesPreciosCumplidas : Bool := true -- previsiones sobre el índice de precios
  revisionSemestralFijada : Bool := false
  revisionSMI : Bool := false               -- hubo revisión del SMI
  salariosProfesionalesSuperiores : Bool := false -- salarios, en su conjunto y cómputo anual, superiores al SMI
  -- a27.2
  smiMensual : Nat := 150000                -- céntimos
  smiAnual : Nat := 1800000                 -- céntimos
  gratificacionExtraordinaria : Bool := false -- se percibe junto con el salario mensual
  incluidaParteProporcional : Bool := false -- la parte proporcional está incluida en el salario mensual
  hayEmbargo : Bool := false
  embargo : Nat := 0                        -- céntimos embargados
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a27.1 «las organizaciones sindicales y asociaciones empresariales más representativas»:
  ¿las organizaciones consultadas son las más representativas? -/
  consultaRepresentativa : Bool
  /-- a27.1 «La coyuntura económica general»: ¿qué cuenta como tener en cuenta la coyuntura
  económica general? -/
  coyunturaTenidaEnCuenta : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

/-- Límite de inembargabilidad. Si el salario mensual incluye la parte proporcional de las
pagas extraordinarias, el límite es el SMI anual prorrateado entre doce meses; si, en cambio,
se percibe una gratificación o paga extraordinaria junto con el salario mensual, el límite es
el doble del SMI mensual; en otro caso, el propio SMI mensual. -/
def limiteInembargable (s : Caso) : Nat :=
  if s.incluidaParteProporcional then s.smiAnual / 12
  else if s.gratificacionExtraordinaria then 2 * s.smiMensual
  else s.smiMensual

def normas (L : Lectura) : Normas Caso := [
  -- a27.1: los criterios a)-d) se integran en la conducta; «más representativas» y
  -- «coyuntura económica general» son términos abiertos leídos de `L`.
  { id := "1.n1", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "El Gobierno fijará, previa consulta con las organizaciones sindicales y asociaciones empresariales más representativas, anualmente, el salario mínimo interprofesional, teniendo en cuenta:",
    supuesto := fun _ => true,
    conducta := fun s => s.fijadoSMIAnual && s.consultaRealizada && L.consultaRepresentativa &&
      s.indicePreciosConsiderado && s.productividadConsiderada &&
      s.participacionRentaConsiderada && L.coyunturaTenidaEnCuenta },
  -- destinatario implícito: el Gobierno.
  { id := "1.n2", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "Igualmente se fijará una revisión semestral para el caso de que no se cumplan las previsiones sobre el índice de precios citado.",
    supuesto := fun s => !s.previsionesPreciosCumplidas,
    conducta := fun s => s.revisionSemestralFijada },
  { id := "1.n3", modalidad := .efecto,
    texto := "La revisión del salario mínimo interprofesional no afectará a la estructura ni a la cuantía de los salarios profesionales cuando estos, en su conjunto y cómputo anual, fueran superiores a aquel.",
    supuesto := fun s => s.revisionSMI && s.salariosProfesionalesSuperiores,
    conducta := fun _ => true },
  -- a27.2: la inembargabilidad se modela como efecto: el embargo es inembargable
  -- (ineficaz) cuando no excede del límite calculado.
  { id := "2.n1", modalidad := .efecto,
    texto := "El salario mínimo interprofesional, en su cuantía, tanto anual como mensual, es inembargable.",
    supuesto := fun s => s.hayEmbargo,
    conducta := fun s => s.embargo <= limiteInembargable s },
  { id := "2.n2", modalidad := .definicion,
    texto := "se tendrán en cuenta tanto el periodo de devengo como la forma de cómputo, se incluya o no el prorrateo de las pagas extraordinarias",
    supuesto := fun _ => true, conducta := fun _ => true },
  { id := "2.n3", modalidad := .efecto,
    texto := "garantizándose la inembargabilidad de la cuantía que resulte en cada caso",
    supuesto := fun s => s.hayEmbargo,
    conducta := fun s => s.embargo <= limiteInembargable s },
  { id := "2.n4", modalidad := .definicion,
    texto := "el límite de inembargabilidad estará constituido por el doble del importe del salario mínimo interprofesional mensual",
    supuesto := fun s => s.gratificacionExtraordinaria && !s.incluidaParteProporcional,
    conducta := fun _ => true },
  { id := "2.n5", modalidad := .definicion,
    texto := "el límite de inembargabilidad estará constituido por el importe del salario mínimo interprofesional en cómputo anual prorrateado entre doce meses",
    supuesto := fun s => s.incluidaParteProporcional,
    conducta := fun _ => true }
]

def cumpleId (ns : Normas Caso) (id : String) (s : Caso) : Bool :=
  (ns.filterMap fun n => if n.id == id then some n else none).any fun n => aplica ns n s

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id
def veredictoInfraccion (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id
def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => cumpleId (normas L) id s

/-- SMI fijado con consulta y criterios, pero «más representativas» y «coyuntura económica
general» son abiertos: la conformidad depende de la lectura. -/
example : veredictoConforme { fijadoSMIAnual := true, consultaRealizada := true }
    = .interpretativo := by decide +kernel

/-- Sin fijación anual, la obligación del Gobierno se infringe en toda lectura. -/
example : veredictoConforme { } = .contradictorio := by decide +kernel

/-- Previsiones de precios incumplidas y sin revisión semestral: se infringe 1.n2 en toda
lectura. -/
example : veredictoInfraccion "1.n2"
    { previsionesPreciosCumplidas := false, revisionSemestralFijada := false }
    = .robusto := by decide +kernel

/-- Previsiones cumplidas: 1.n2 no llega a aplicarse, luego no se infringe en ninguna lectura. -/
example : veredictoInfraccion "1.n2" { previsionesPreciosCumplidas := true }
    = .contradictorio := by decide +kernel

/-- Revisión del SMI con salarios profesionales superiores: produce el efecto de no
afectación en toda lectura. -/
example : veredictoEfecto "1.n3"
    { revisionSMI := true, salariosProfesionalesSuperiores := true }
    = .robusto := by decide +kernel

/-- Embargo de exactamente el doble del SMI mensual (hay gratificación extraordinaria):
la inembargabilidad cubre el embargo en toda lectura. -/
example : veredictoEfecto "2.n1"
    { hayEmbargo := true, embargo := 300000, gratificacionExtraordinaria := true }
    = .robusto := by decide +kernel

/-- Embargo que excede el límite: el efecto de inembargabilidad no se produce. -/
example : veredictoEfecto "2.n1"
    { hayEmbargo := true, embargo := 300001, gratificacionExtraordinaria := true }
    = .contradictorio := by decide +kernel

/-- Con gratificación extraordinaria y sin parte proporcional incluida, aplica la regla del
doble del SMI mensual. -/
example : veredictoAplica "2.n4" { gratificacionExtraordinaria := true }
    = .robusto := by decide +kernel

/-- Con la parte proporcional incluida, aplica la regla del SMI anual prorrateado. -/
example : veredictoAplica "2.n5" { incluidaParteProporcional := true }
    = .robusto := by decide +kernel

/-- Embargo igual al SMI anual prorrateado entre doce meses (1 800 000 / 12 = 150 000):
queda dentro del límite y la inembargabilidad opera. -/
example : veredictoEfecto "2.n1"
    { hayEmbargo := true, embargo := 150000, incluidaParteProporcional := true }
    = .robusto := by decide +kernel

end ET.A27
