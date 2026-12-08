import LexBOE
/-!
# Disposición adicional tercera — Negociación colectiva y contrato fijo de obra

Modelado:
* El artículo no contiene términos abiertos clásicos («causa justificada», «razonable»…);
  su ambigüedad está en el alcance de «sin perjuicio» y de «pueda establecerse», que se
  recogen como `Bool` de `Lectura` y cuantifican los veredictos.
* Las referencias a los artículos 15.1.a), 15.5 y 49.1.c) del ET y a la disposición
  adicional tercera de la Ley 32/2006 no se formalizan (regla 6); se mencionan en comentarios.
* Dinero en céntimos.
-/

namespace ET.Datercera
open LexBOE

/-- Hechos de una situación de negociación colectiva sobre el contrato fijo de obra. -/
structure Caso where
  /-- El caso encaja en el art. 15.1.a) y 5 o en el art. 49.1.c) del ET. -/
  afectaArticulosCitados : Bool := true
  /-- El convenio colectivo establece una regulación del contrato fijo de obra. -/
  convenioRegula : Bool := false
  /-- Esa regulación incluye la indemnización por cese. -/
  incluyeIndemnizacion : Bool := false
  /-- La regulación es de un convenio aún por establecer («pueda establecerse»). -/
  convenioPendiente : Bool := false
  -- ref: Ley 32/2006, de 18 de octubre, DA 3.ª
  /-- La negociación se ajusta a la DA 3.ª de la Ley 32/2006. -/
  conformeLey32 : Bool := true
  /-- Importe de la indemnización por cese pactada, en céntimos. -/
  indemnizacionCentesimos : Nat := 0
  deriving Repr

/-- Términos abiertos / ambigüedades: uno por aparición. -/
structure Lectura where
  /-- «se entiende sin perjuicio de lo que se establece o pueda establecerse»: ¿el contenido
  del convenio desplaza a los artículos citados (true) o sólo convive con ellos sin alterar
  su sentido (false)? -/
  convenioPrevalece : Bool
  /-- «o pueda establecerse»: ¿el precepto ampara también convenios aún no suscritos (true)
  o sólo los ya vigentes (false)? -/
  amparaFuturos : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

-- NO FORMALIZADO: el contenido sustantivo de los ET arts. 15.1.a), 15.5 y 49.1.c) no
-- pertenece a este artículo; sólo se formaliza su lectura «sin perjuicio» del convenio.
-- ref: ET art. 15.1.a), ET art. 15.5, ET art. 49.1.c)

def normas (L : Lectura) : Normas Caso := [
  -- permiso: la negociación colectiva puede establecer la regulación
  { id := "n1", modalidad := .permiso, destinatario := "la negociación colectiva",
    texto := "pueda establecerse sobre la regulación del contrato fijo de obra, incluida su indemnización por cese, en la negociación colectiva",
    supuesto := fun s => s.conformeLey32, conducta := fun s => s.convenioRegula },
  -- definicion: alcance de los artículos citados
  { id := "n2", modalidad := .definicion, destinatario := "artículo 15.1.a) y 5 y artículo 49.1.c) del ET",
    texto := "se entiende sin perjuicio de lo que se establece o pueda establecerse sobre la regulación del contrato fijo de obra",
    supuesto := fun s => s.afectaArticulosCitados, conducta := fun s => s.convenioRegula },
  -- efecto: la regulación del convenio se aplica
  { id := "n3", modalidad := .efecto,
    texto := "lo que se establece o pueda establecerse sobre la regulación del contrato fijo de obra, incluida su indemnización por cese, en la negociación colectiva",
    supuesto := fun s => s.afectaArticulosCitados && s.convenioRegula && s.conformeLey32,
    conducta := fun s => s.convenioRegula },
  -- efecto: la indemnización por cese pactada
  { id := "n4", modalidad := .efecto,
    texto := "incluida su indemnización por cese",
    supuesto := fun s => s.convenioRegula && s.incluyeIndemnizacion && s.conformeLey32,
    conducta := fun s => s.incluyeIndemnizacion },
  -- efecto dependiente de la lectura de «sin perjuicio»
  { id := "n5", modalidad := .efecto,
    texto := "se entiende sin perjuicio",
    supuesto := fun s => s.afectaArticulosCitados && s.convenioRegula,
    conducta := fun s => L.convenioPrevalece },
  -- efecto dependiente de la lectura de «pueda establecerse»
  { id := "n6", modalidad := .efecto,
    texto := "pueda establecerse",
    supuesto := fun s => s.convenioPendiente && s.convenioRegula && s.conformeLey32,
    conducta := fun s => L.amparaFuturos }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Convenio conforme que regula el fijo de obra con indemnización: el efecto n4 se produce
en toda lectura. -/
example : veredictoEfecto "n4" { convenioRegula := true, incluyeIndemnizacion := true } = .robusto := by decide +kernel

/-- Sin convenio regulador, no se produce el efecto n4. -/
example : veredictoEfecto "n4" { convenioRegula := false } = .contradictorio := by decide +kernel

/-- Convenio conforme con indemnización: el efecto n3 se produce en toda lectura. -/
example : veredictoEfecto "n3" { convenioRegula := true, incluyeIndemnizacion := true } = .robusto := by decide +kernel

/-- Sin convenio, el efecto n3 no se produce. -/
example : veredictoEfecto "n3" { convenioRegula := false } = .contradictorio := by decide +kernel

/-- ¿El convenio «desplaza» los artículos citados? Depende de la lectura de «sin perjuicio». -/
example : veredictoEfecto "n5" { convenioRegula := true } = .interpretativo := by decide +kernel

/-- ¿Ampara «pueda establecerse» convenios futuros? Depende de la lectura. -/
example : veredictoEfecto "n6" { convenioRegula := true, convenioPendiente := true } = .interpretativo := by decide +kernel

/-- El artículo no contiene prohibiciones ni obligaciones: toda situación es conforme. -/
example : veredictoConforme { } = .robusto := by decide +kernel

end ET.Datercera
