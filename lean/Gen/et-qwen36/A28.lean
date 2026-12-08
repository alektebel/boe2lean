import LexBOE
/-!
# ET art. 28 — Igualdad de remuneración por razón de sexo

Modelado:
* Diferencias salariales como porcentaje entero (`Nat`); no hay duraciones ni dinero.
* Cada término abierto («de igual valor», «motivos no relacionados con el sexo») es un `Bool`
  de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A28
open LexBOE

/-- Hechos de una situación de igualdad retributiva. -/
structure Caso where
  -- a28.1
  comparacionPosible : Bool := false    -- hay personas de sexos distintos que comparan
  mismoTrabajo : Bool := false
  funcionesEquivalentes : Bool := false -- naturaleza de funciones, condiciones, etc.
  retribucionIgualPagada : Bool := true
  discriminacionSexo : Bool := false
  -- a28.2
  plantilla : Nat := 100
  registroLlevado : Bool := true
  accesoSolicitado : Bool := false
  accesoConcedido : Bool := false
  informacionFacilitada : Bool := false
  informacionIdentificable : Bool := false
  -- a28.3
  diferenciaPromedios : Nat := 0        -- porcentaje
  justificacionIncluida : Bool := false
  -- a28.4
  comunicacionRealizada : Bool := false
  comunicacionPermitida : Bool := true
  clausulaRetribucion : Bool := false
  clausulaImpideDivulgacion : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a28.1 «un trabajo de igual valor» (así también a28.2 «de igual valor» y a28.4
  «un trabajo de igual valor»): ¿los trabajos son de igual valor? -/
  igualValor : Bool
  /-- a28.3 «motivos no relacionados con el sexo de las personas trabajadoras»: ¿la
  diferencia salarial responde a motivos no relacionados con el sexo? -/
  motivosNoRelacionados : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- a28.1. «satisfecha directa o indirectamente, y cualquiera que sea la naturaleza de la
  -- misma, salarial o extrasalarial» se da por absorbido en `retribucionIgualPagada`.
  { id := "1.n1", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario está obligado a pagar por la prestación de un mismo trabajo o de un trabajo de igual valor la misma retribución",
    supuesto := fun s => s.comparacionPosible && (s.mismoTrabajo || L.igualValor),
    conducta := fun s => s.retribucionIgualPagada },
  { id := "1.n2", modalidad := .prohibicion,
    texto := "sin que pueda producirse discriminación alguna por razón de sexo en ninguno de los elementos o condiciones de aquella",
    supuesto := fun s => s.comparacionPosible && (s.mismoTrabajo || L.igualValor),
    conducta := fun s => s.discriminacionSexo },
  { id := "1.n3", modalidad := .definicion,
    texto := "Un trabajo tendrá igual valor que otro cuando la naturaleza de las funciones o tareas efectivamente encomendadas",
    supuesto := fun s => s.comparacionPosible && s.funcionesEquivalentes,
    conducta := fun s => L.igualValor },
  -- a28.2
  { id := "2.n1", modalidad := .obligacion, destinatario := "El empresario",
    texto := "El empresario está obligado a llevar un registro con los valores medios de los salarios",
    supuesto := fun _ => true, conducta := fun s => s.registroLlevado },
  { id := "2.n2", modalidad := .derecho, destinatario := "Las personas trabajadoras",
    texto := "Las personas trabajadoras tienen derecho a acceder, a través de la representación legal de los trabajadores en la empresa, al registro salarial de la misma",
    supuesto := fun s => s.accesoSolicitado, conducta := fun s => s.accesoConcedido },
  -- La identificabilidad no impide el derecho: se registra como efecto, no como excepción.
  -- NO FORMALIZADO: «sin perjuicio de las obligaciones de confidencialidad y de las demás
  -- garantías previstas en la normativa de protección de datos personales» (norma externa).
  { id := "2.n3", modalidad := .efecto,
    texto := "no impedirá el derecho de información reconocido a la representación legal de las personas trabajadoras",
    supuesto := fun s => s.informacionFacilitada && s.informacionIdentificable,
    conducta := fun _ => true },
  -- a28.3. La justificación debe ser sustantivamente adecuada: si se incluye, los motivos
  -- han de ser (según la lectura) no relacionados con el sexo.
  { id := "3.n1", modalidad := .obligacion, destinatario := "el empresario",
    texto := "el empresario deberá incluir en el Registro salarial una justificación de que dicha diferencia responde a motivos no relacionados con el sexo de las personas trabajadoras",
    supuesto := fun s => s.plantilla ≥ 50 && s.diferenciaPromedios ≥ 25,
    conducta := fun s => s.justificacionIncluida && (!s.justificacionIncluida || L.motivosNoRelacionados) },
  { id := "3.n2", modalidad := .obligacion, destinatario := "el empresario",
    texto := "En empresas de cien o más personas trabajadoras la citada justificación deberá incluirse en el Registro cuando la diferencia entre promedios de uno u otro sexo sea de, al menos, el cinco por ciento",
    supuesto := fun s => s.plantilla ≥ 100 && s.diferenciaPromedios ≥ 5,
    conducta := fun s => s.justificacionIncluida },
  -- a28.4. La cláusula final «a efectos del cumplimiento del principio de igualdad de
  -- retribución…» es de finalidad, no condiciona el nacimiento del derecho.
  { id := "4.n1", modalidad := .derecho, destinatario := "Las personas trabajadoras",
    texto := "Las personas trabajadoras tendrán derecho a comunicar o revelar información sobre su propia retribución",
    supuesto := fun s => s.comunicacionRealizada, conducta := fun s => s.comunicacionPermitida },
  { id := "4.n2", modalidad := .nulidad,
    texto := "Se entenderán nulas y sin efectos todas las cláusulas contractuales que impidan a las personas trabajadoras la divulgación de información sobre su retribución",
    supuesto := fun s => s.clausulaRetribucion && s.clausulaImpideDivulgacion,
    conducta := fun s => s.clausulaRetribucion }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Mismo trabajo, misma retribución pagada: conforme en toda lectura. -/
example : veredictoConforme
    { comparacionPosible := true, mismoTrabajo := true, retribucionIgualPagada := true }
    = .robusto := by decide +kernel

/-- Mismo trabajo, retribución distinta: infracción en toda lectura. -/
example : veredictoConforme
    { comparacionPosible := true, mismoTrabajo := true, retribucionIgualPagada := false }
    = .contradictorio := by decide +kernel

/-- Trabajo distinto del mismo valor con retribución desigual: depende de leer «igual valor»
como equivalente o no. -/
example : veredictoConforme
    { comparacionPosible := true, mismoTrabajo := false, retribucionIgualPagada := false }
    = .interpretativo := by decide +kernel

/-- Empresa sin registro salarial: infracción en toda lectura. -/
example : veredictoConforme { registroLlevado := false } = .contradictorio := by decide +kernel

/-- Registro llevado y acceso al mismo concedido: conforme. -/
example : veredictoConforme
    { registroLlevado := true, accesoSolicitado := true, accesoConcedido := true }
    = .robusto := by decide +kernel

/-- Acceso al registro solicitado y denegado: se infringe el derecho en toda lectura. -/
example : veredictoConforme
    { accesoSolicitado := true, accesoConcedido := false } = .contradictorio := by decide +kernel

/-- Información identificable: el derecho de información se mantiene (efecto 2.n3). -/
example : veredictoEfecto "2.n3"
    { informacionFacilitada := true, informacionIdentificable := true } = .robusto := by decide +kernel

/-- Empresa de 50, diferencia del 25 %, sin justificación: infracción en toda lectura. -/
example : veredictoConforme
    { plantilla := 50, diferenciaPromedios := 25, justificacionIncluida := false }
    = .contradictorio := by decide +kernel

/-- Empresa de 100, diferencia del 5 %, sin justificación: infracción en toda lectura. -/
example : veredictoConforme
    { plantilla := 100, diferenciaPromedios := 5, justificacionIncluida := false }
    = .contradictorio := by decide +kernel

/-- Empresa de 100, diferencia del 5 %, con justificación: conforme. -/
example : veredictoConforme
    { plantilla := 100, diferenciaPromedios := 5, justificacionIncluida := true }
    = .robusto := by decide +kernel

/-- Empresa de 50, diferencia del 25 %, con justificación: basta que los motivos «no
relacionados con el sexo» lo sean según la lectura. -/
example : veredictoConforme
    { plantilla := 50, diferenciaPromedios := 25, justificacionIncluida := true }
    = .interpretativo := by decide +kernel

/-- Divulgación de la propia retribución permitida: conforme. -/
example : veredictoConforme
    { comunicacionRealizada := true, comunicacionPermitida := true } = .robusto := by decide +kernel

/-- Divulgación de la propia retribución impedida: se infringe el derecho. -/
example : veredictoConforme
    { comunicacionRealizada := true, comunicacionPermitida := false } = .contradictorio := by decide +kernel

/-- Cláusula contractual que impide divulgar la retribución: nula (efecto 4.n2). -/
example : veredictoEfecto "4.n2"
    { clausulaRetribucion := true, clausulaImpideDivulgacion := true } = .robusto := by decide +kernel

end ET.A28
