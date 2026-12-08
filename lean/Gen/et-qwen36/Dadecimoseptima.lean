import LexBOE
/-!
# ET disposición adicional decimoséptima — Suspensión del contrato de trabajo y reducción
de jornada en las Administraciones Públicas

El texto excluye la aplicación del art. 47 ET a las Administraciones Públicas, a sus
entidades de derecho público vinculadas o dependientes y a otros organismos públicos, salvo
las que se financien mayoritariamente con ingresos obtenidos como contrapartida de
operaciones realizadas en el mercado.

Modelado:
* El contenido del art. 47 ET no se formaliza (ref: ET art. 47); sólo se registran el
  efecto de exclusión (n1) y su excepción (n2).
* Dinero en céntimos. «Mayoritariamente» y «contrapartida de operaciones realizadas en el
  mercado» son términos abiertos: se leen de `Lectura` y los veredictos cuantifican sobre
  ellos.
* La disposición no tiene apartados numerados; las dos normas corresponden a la única frase
  del texto (ids al estilo del ejemplo, sin prefijo de apartado).
-/

namespace ET.Dadecimoseptima
open LexBOE

/-- Hechos de una situación: condición de sector público y estructura de ingresos. -/
structure Caso where
  administracionPublica : Bool := false
  entidadDerechoPublico : Bool := false  -- vinculada o dependiente de una o varias AP
  otroOrganismoPublico : Bool := false
  ingresosMercado : Centimos := 0        -- contraprestación de operaciones de mercado
  ingresosActividad : Centimos := 0      -- otros ingresos de actividad económica
  ingresosTransferencias : Centimos := 0 -- transferencias y otros ingresos no de actividad
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «mayoritariamente»: ¿la mayoría se valora sobre el total de ingresos de la entidad
  (true) o sólo sobre sus ingresos de actividad, excluyendo las transferencias (false)? -/
  mayoriaSobreTotales : Bool
  /-- «contrapartida de operaciones realizadas en el mercado»: ¿sólo la contraprestación
  directa de operaciones de mercado (true) o también los demás ingresos de actividad
  económica (false)? -/
  contrapartidaEstricta : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def ingresosTotales (s : Caso) : Nat :=
  s.ingresosMercado + s.ingresosActividad + s.ingresosTransferencias

/-- Ingresos computables como «obtenidos como contrapartida de operaciones realizadas en
el mercado», según la lectura de ese término abierto. -/
def ingresosDeMercado (L : Lectura) (s : Caso) : Nat :=
  if L.contrapartidaEstricta then s.ingresosMercado else s.ingresosMercado + s.ingresosActividad

/-- ¿La entidad «se financia mayoritariamente» con esos ingresos? -/
def financiadaMayoritariamente (L : Lectura) (s : Caso) : Bool :=
  let m := ingresosDeMercado L s
  if L.mayoriaSobreTotales then 2 * m > ingresosTotales s
  else 2 * m > s.ingresosMercado + s.ingresosActividad

def esSectorPublico (s : Caso) : Bool :=
  s.administracionPublica || s.entidadDerechoPublico || s.otroOrganismoPublico

def normas (L : Lectura) : Normas Caso := [
  -- ref: ET art. 47. NO FORMALIZADO: el contenido del art. 47 (suspensión y reducción de
  -- jornada); sólo se registra su exclusión como efecto.
  { id := "n1", modalidad := .efecto,
    texto := "Lo previsto en el artículo 47 no será de aplicación a las Administraciones Públicas y a las entidades de derecho público vinculadas o dependientes de una o varias de ellas y de otros organismos públicos",
    supuesto := fun s => esSectorPublico s, conducta := fun _ => true },
  { id := "n2", modalidad := .efecto, excepcionDe := ["n1"],
    texto := "salvo a aquellas que se financien mayoritariamente con ingresos obtenidos como contrapartida de operaciones realizadas en el mercado",
    supuesto := fun s => esSectorPublico s && financiadaMayoritariamente L s,
    conducta := fun _ => true }
]

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Administración Pública sin ingresos de mercado: la exclusión del art. 47 se produce en
toda lectura. -/
example : veredictoEfecto "n1" { administracionPublica := true } = .robusto := by decide +kernel

/-- Otro organismo público sin ingresos: idem. -/
example : veredictoEfecto "n1" { otroOrganismoPublico := true } = .robusto := by decide +kernel

/-- Entidad no incluida en el supuesto (ningún campo de sector público): la exclusión no
opera en ninguna lectura. -/
example : veredictoEfecto "n1" {} = .contradictorio := by decide +kernel

/-- AP financiada mayoritariamente con ingresos de mercado (9000 de 10000): la excepción
aplica en toda lectura, de modo que n1 no se produce. -/
example : veredictoEfecto "n1"
    { administracionPublica := true, ingresosMercado := 9000, ingresosTransferencias := 1000 }
    = .contradictorio := by decide +kernel

/-- …y en esa misma situación el efecto de la excepción (n2) se produce siempre. -/
example : veredictoEfecto "n2"
    { administracionPublica := true, ingresosMercado := 9000, ingresosTransferencias := 1000 }
    = .robusto := by decide +kernel

/-- Entidad de derecho público con 5000 de 6000 ingresos de mercado: n2 en toda lectura. -/
example : veredictoEfecto "n2"
    { entidadDerechoPublico := true, ingresosMercado := 5000, ingresosTransferencias := 1000 }
    = .robusto := by decide +kernel

/-- AP con 4000 de mercado, 4000 de actividad y 2000 de transferencias: si «mayoritariamente»
se valora sobre el total y «contrapartida» es estricta, no hay mayoría (4000 de 10000); si
«contrapartida» incluye la actividad, sí la hay (8000 de 10000). Depende de la lectura. -/
example : veredictoEfecto "n1"
    { administracionPublica := true, ingresosMercado := 4000, ingresosActividad := 4000,
      ingresosTransferencias := 2000 }
    = .interpretativo := by decide +kernel

/-- El mismo caso para la excepción: también dependiente de la lectura. -/
example : veredictoEfecto "n2"
    { administracionPublica := true, ingresosMercado := 4000, ingresosActividad := 4000,
      ingresosTransferencias := 2000 }
    = .interpretativo := by decide +kernel

end ET.Dadecimoseptima
