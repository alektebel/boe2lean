/-!
# LexBOE — núcleo

Biblioteca mínima para formalizar apartados del BOE.

* Cada artículo define su propio `Caso` (los hechos relevantes de una situación) y su
  `Lectura` (un `Bool` por cada aparición de un término abierto: «causa justificada»,
  «razonable»…). Un término abierto nunca se resuelve: se cuantifica sobre él.
* Una `Norma` es una regla con modalidad deóntica, supuesto de hecho y conducta, ambos
  decidibles (`Bool`), para que los casos de prueba se comprueben con `decide`.
* Excepciones explícitas (`excepcionDe`); las implícitas se marcan `implicita` y se cuentan, con semántica por defecto al estilo Catala:
  la norma general aplica salvo que aplique una excepción suya. Sin lex specialis/posterior.
* Veredictos de una afirmación: robusta (cierta en toda lectura), contradictoria (falsa en
  toda lectura) o dependiente de la interpretación.
-/

namespace LexBOE

inductive Modalidad where
  | obligacion   -- deberá, está obligado a
  | prohibicion  -- no podrá
  | permiso      -- podrá
  | derecho      -- tendrá derecho a (obligación correlativa de otro)
  | nulidad      -- será nulo
  | definicion   -- se entiende por
  | efecto       -- consecuencia jurídica automática
  deriving Repr, DecidableEq, Inhabited

/-- Una regla. `σ` es el tipo de situación del artículo. -/
structure Norma (σ : Type) where
  id : String
  modalidad : Modalidad
  /-- Destinatario, copiado del texto. -/
  destinatario : String := ""
  /-- Supuesto de hecho (conjunción de las condiciones). -/
  supuesto : σ → Bool
  /-- La conducta regulada o el efecto producido. -/
  conducta : σ → Bool
  /-- Ids de las normas que esta excepciona. -/
  excepcionDe : List String := []
  /-- La excepción no está marcada en el texto (p. ej. lex specialis): supuesto del
  formalizador, se cuenta aparte. -/
  implicita : Bool := false
  /-- Texto literal de la consecuencia, para trazabilidad. -/
  texto : String := ""

abbrev Normas (σ : Type) := List (Norma σ)

instance {σ : Type} : Inhabited (Norma σ) :=
  ⟨{ id := "", modalidad := .efecto, supuesto := fun _ => false, conducta := fun _ => false }⟩

variable {σ : Type}

/-- ¿Aplica `n` en `s`? Su supuesto se cumple y no aplica ninguna excepción suya.
`fuel` acota la cadena de excepciones (la longitud de la lista basta). -/
def aplicaF (ns : Normas σ) : Nat → Norma σ → σ → Bool
  | 0, n, s => n.supuesto s
  | k+1, n, s => n.supuesto s &&
      !(ns.any fun m => m.excepcionDe.contains n.id && aplicaF ns k m s)

def aplica (ns : Normas σ) (n : Norma σ) (s : σ) : Bool := aplicaF ns ns.length n s

/-- La situación `s` infringe `n`. -/
def infringe (ns : Normas σ) (n : Norma σ) (s : σ) : Bool :=
  aplica ns n s && match n.modalidad with
    | .obligacion | .derecho => !n.conducta s
    | .prohibicion => n.conducta s
    | _ => false

/-- Ids de las normas infringidas. Vacío = situación conforme. -/
def infracciones (ns : Normas σ) (s : σ) : List String :=
  (ns.filter fun n => infringe ns n s).map (·.id)

def conforme (ns : Normas σ) (s : σ) : Bool := (infracciones ns s).isEmpty

/-- Ids de las nulidades y efectos que se producen en `s`. -/
def efectos (ns : Normas σ) (s : σ) : List String :=
  (ns.filter fun n => (n.modalidad == .nulidad || n.modalidad == .efecto) && aplica ns n s
      && n.conducta s).map (·.id)

/-- Conflicto: un permiso y una prohibición aplican a la vez sobre una conducta realizada
y ninguno excepciona al otro (RQ4: se informa, no se resuelve). -/
def conflictos (ns : Normas σ) (s : σ) : List (String × String) :=
  ns.flatMap fun p => ns.filterMap fun q =>
    if p.modalidad == .permiso && q.modalidad == .prohibicion
        && aplica ns p s && aplica ns q s && p.conducta s && q.conducta s
        && !p.excepcionDe.contains q.id && !q.excepcionDe.contains p.id
    then some (p.id, q.id) else none

/-! ## Lecturas y veredictos -/

/-- Tipos con una enumeración explícita de sus valores (las lecturas posibles). -/
class Enumerable (α : Type) where
  todos : List α

instance : Enumerable Bool := ⟨[true, false]⟩
instance : Enumerable Unit := ⟨[()]⟩

inductive Veredicto where
  | robusto          -- cierto en toda lectura
  | contradictorio   -- falso en toda lectura
  | interpretativo   -- depende de cómo se lean los términos abiertos
  deriving Repr, DecidableEq

def veredicto {L : Type} [Enumerable L] (p : L → Bool) : Veredicto :=
  let vs := (Enumerable.todos (α := L)).map p
  if vs.all id then .robusto else if vs.all (! ·) then .contradictorio else .interpretativo

/-- Veredicto restringido a las lecturas que admite una interpretación (p. ej. doctrina del
Tribunal Supremo que fija un término abierto en función de los hechos). Si no admite ninguna, la
interpretación es incompatible con la formalización: `none`. -/
def veredictoBajo {L : Type} [Enumerable L] (admite : L → Bool) (p : L → Bool) : Option Veredicto :=
  let vs := ((Enumerable.todos (α := L)).filter admite).map p
  if vs.isEmpty then none
  else if vs.all id then some .robusto
  else if vs.all (! ·) then some .contradictorio
  else some .interpretativo

/-! ## Tiempo y dinero -/

/-- Fechas como número de día; duraciones en la unidad que fije el artículo. -/
abbrev Dia := Nat
/-- Dinero en céntimos. -/
abbrev Centimos := Nat

/-- Reducción proporcional: `base * parte / total`, redondeando hacia abajo. -/
def proporcional (base parte total : Nat) : Nat := base * parte / total

/-! ## Referencias -/

/-- Referencia a otra norma, sin contenido: un término etiquetado. Scripts aparte
comprueban que el destino existe y está vigente. -/
inductive Referencia where
  | interna (objetivo : String)   -- "ET art. 48.4"
  | externa (objetivo : String)   -- "LGSS art. 205", "convenio colectivo"
  deriving Repr, DecidableEq

end LexBOE
