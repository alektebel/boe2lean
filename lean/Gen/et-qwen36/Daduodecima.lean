import LexBOE
/-!
# Disposición adicional duodécima — Preavisos

Modelado:
* La disposición no tiene apartado numerado; los ids usan el apartado "0".
* Duraciones en días; «un mes» = 30 días (aproximación del formalizador).
* «alta movilidad del personal» es un término abierto: un `Bool` de `Lectura`; los
  veredictos cuantifican sobre él.
* Los umbrales «diez por ciento» son numéricos, no abiertos: porcentajes en `Nat`.
* «previa consulta …» es condición del faculty; además se formaliza como obligación
  deóntica (si el Gobierno reduce el plazo, debía haber consultado), para captar su
  contenido imperativo.
* ref: ET art. 67.1 (plazo mínimo de preaviso de un mes): referencia, no se formaliza.
-/

namespace ET.Daduodecima
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de preaviso. -/
structure Caso where
  plazoPreavisoFijado : Nat := mes       -- días; el mínimo legal es un mes
  consultaSindical : Bool := false       -- hubo consulta con organizaciones sindicales
  consultaEmpresarial : Bool := false    -- hubo consulta con asociaciones empresariales
  pctRepresentantesTrabajadores : Nat := 0  -- % de representantes de los trabajadores
  pctEmpresarios : Nat := 0                 -- % de empresarios
  pctTrabajadoresAfectados : Nat := 0       -- % de trabajadores afectados
  deriving Repr

/-- ¿El Gobierno ha fijado un plazo inferior al mínimo legal de un mes? -/
def plazoReducido (s : Caso) : Bool := s.plazoPreavisoFijado < mes

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «en los sectores de actividad con alta movilidad del personal»: ¿el sector de
  actividad tiene alta movilidad del personal? -/
  altaMovilidad : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

/-- La consulta previa exigida por el texto: sindical (≥ 10 % de representantes) y
  empresarial (≥ 10 % de empresarios y de trabajadores afectados). -/
def consultaRequerida (s : Caso) : Bool :=
  s.consultaSindical && s.pctRepresentantesTrabajadores ≥ 10 &&
    s.consultaEmpresarial && s.pctEmpresarios ≥ 10 && s.pctTrabajadoresAfectados ≥ 10

def normas (L : Lectura) : Normas Caso := [
  -- Faculty del Gobierno, condicionado al sector y a la consulta previa.
  { id := "0.n1", modalidad := .permiso, destinatario := "El Gobierno",
    texto := "El Gobierno podrá reducir el plazo mínimo de preaviso de un mes",
    supuesto := fun s => L.altaMovilidad && consultaRequerida s,
    conducta := plazoReducido },
  -- «previa consulta …»: requisito del faculty, leído además como obligación deóntica:
  -- si el Gobierno reduce el plazo, estaba obligado a consultar antes.
  { id := "0.n2", modalidad := .obligacion, destinatario := "El Gobierno",
    texto := "previa consulta con las organizaciones sindicales que en ese ámbito funcional ostenten, al menos, el diez por ciento de los representantes de los trabajadores, y con las asociaciones empresariales que cuenten con el diez por ciento de los empresarios y de los trabajadores afectados por el mismo ámbito funcional",
    supuesto := plazoReducido,
    conducta := consultaRequerida }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- ¿Habilita la norma el faculty de reducir? -/
def veredictoHabilita (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == "0.n1" && aplica (normas L) n s

/-- Reducción de 15 días sin consulta previa: se infringe la obligación de consultar
en toda lectura. -/
example : veredictoConforme { plazoPreavisoFijado := 15 } = .contradictorio := by decide +kernel

/-- Reducción con consulta previa y umbrales cumplidos: conforme en toda lectura (el
faculty es un permiso y la obligación de consultar se satisface). -/
example : veredictoConforme
    { plazoPreavisoFijado := 15, consultaSindical := true, consultaEmpresarial := true,
      pctRepresentantesTrabajadores := 10, pctEmpresarios := 10, pctTrabajadoresAfectados := 10 }
    = .robusto := by decide +kernel

/-- Sindicato consultado con sólo el 9 % de los representantes: la consulta no es la
exigida; si se reduce, se infringe en toda lectura. -/
example : veredictoConforme
    { plazoPreavisoFijado := 15, consultaSindical := true, consultaEmpresarial := true,
      pctRepresentantesTrabajadores := 9, pctEmpresarios := 10, pctTrabajadoresAfectados := 10 }
    = .contradictorio := by decide +kernel

/-- Sin reducción del plazo, la obligación de consulta previa no se activa: conforme. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- Con todos los hechos cumplidos, que el faculty habilita la reducción depende de si
el sector tiene «alta movilidad del personal». -/
example : veredictoHabilita
    { plazoPreavisoFijado := 15, consultaSindical := true, consultaEmpresarial := true,
      pctRepresentantesTrabajadores := 10, pctEmpresarios := 10, pctTrabajadoresAfectados := 10 }
    = .interpretativo := by decide +kernel

/-- Sin consulta previa, el faculty no habilita la reducción en ninguna lectura. -/
example : veredictoHabilita { plazoPreavisoFijado := 15 } = .contradictorio := by decide +kernel

end ET.Daduodecima
