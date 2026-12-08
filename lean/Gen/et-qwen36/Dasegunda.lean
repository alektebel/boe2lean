import LexBOE
/-!
# ET — Disposición adicional segunda. Contratos para la formación y el aprendizaje.

Modelado:
* Apartado 1: dos consecuencias jurídicas automáticas (efectos):
  (i) no aplicación del límite de edad y de duración a los contratos para la formación
      y el aprendizaje de las letras a) y b) del art. 11.2 suscritos en el marco de
      programas públicos de empleo y formación;
  (ii) no interrupción del cómputo de la duración del contrato por las situaciones de
      incapacidad temporal, riesgo durante el embarazo, maternidad, adopción, guarda con
      fines de adopción, acogimiento, riesgo durante la lactancia y paternidad.
* «Estos contratos» (segunda frase del a1) se lee como los contratos para la formación y
  el aprendizaje de las letras a) y b) del art. 11.2 en general, no sólo los suscritos en
  programas públicos («Asimismo» añade un segundo beneficio a la misma categoría).
* El texto no contiene términos abiertos ni remisiones discrecionales: `Lectura := Unit`.
* Apartado 2: derogado, sin contenido que formalizar.
-/

namespace ET.Dasegunda
open LexBOE

/-- Hechos de una situación sobre contratos para la formación y el aprendizaje. -/
structure Caso where
  /-- Es un contrato para la formación y el aprendizaje de las letras a) y b) del art. 11.2. -/
  contratoFormacion : Bool := false
  /-- Se suscribe en el marco de los programas públicos de empleo y formación. -/
  enProgramaPublico : Bool := false
  /-- Concurre alguna de las situaciones listadas: incapacidad temporal, riesgo durante el
  embarazo, maternidad, adopción, guarda con fines de adopción, acogimiento, riesgo durante
  la lactancia o paternidad. -/
  situacionProtegida : Bool := false
  deriving Repr

/-- Sin términos abiertos en el texto. -/
abbrev Lectura := Unit

-- ref: ET art. 11.2, letras a) y b) (límite de edad y de duración, no formalizado aquí).
-- ref: RDL 7/2015, texto refundido de la Ley de Empleo (programas públicos de empleo y formación).

def normas (L : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .efecto,
    texto := "El límite de edad y de duración para los contratos para la formación y el aprendizaje establecidos en las letras a) y b) del artículo 11.2 no será de aplicación cuando se suscriban en el marco de los programas públicos de empleo y formación contemplados en el texto refundido de la Ley de Empleo",
    supuesto := fun s => s.contratoFormacion && s.enProgramaPublico,
    conducta := fun _ => true },
  { id := "1.n2", modalidad := .efecto,
    texto := "las situaciones de incapacidad temporal, riesgo durante el embarazo, maternidad, adopción, guarda con fines de adopción, acogimiento, riesgo durante la lactancia y paternidad no interrumpirán el cómputo de la duración del contrato",
    supuesto := fun s => s.contratoFormacion && s.situacionProtegida,
    conducta := fun _ => true }
]

-- NO FORMALIZADO: el apartado 2 («(Derogado)») no contiene ninguna regla que formalizar.

/-! ## Casos de prueba -/

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Contrato de formación suscrito en un programa público: el límite de edad y duración no
se aplica en toda lectura. -/
example : veredictoEfecto "1.n1" { contratoFormacion := true, enProgramaPublico := true } = .robusto := by decide +kernel

/-- Contrato de formación fuera de programa público: el efecto no se produce. -/
example : veredictoEfecto "1.n1" { contratoFormacion := true } = .contradictorio := by decide +kernel

/-- Otro contrato en programa público: la exclusión no alcanza a contratos ajenos. -/
example : veredictoEfecto "1.n1" { enProgramaPublico := true } = .contradictorio := by decide +kernel

/-- Contrato de formación con situación protegida: el cómputo de la duración no se
interrumpe. -/
example : veredictoEfecto "1.n2" { contratoFormacion := true, situacionProtegida := true } = .robusto := by decide +kernel

/-- Contrato de formación sin situación protegida: no hay efecto. -/
example : veredictoEfecto "1.n2" { contratoFormacion := true } = .contradictorio := by decide +kernel

/-- Situación protegida en un contrato que no es de formación: no hay efecto. -/
example : veredictoEfecto "1.n2" { situacionProtegida := true } = .contradictorio := by decide +kernel

/-- Caso completo: contrato de formación en programa público con situación protegida;
se produce el primer efecto. -/
example : veredictoEfecto "1.n1"
    { contratoFormacion := true, enProgramaPublico := true, situacionProtegida := true }
    = .robusto := by decide +kernel

/-- …y también el segundo. -/
example : veredictoEfecto "1.n2"
    { contratoFormacion := true, enProgramaPublico := true, situacionProtegida := true }
    = .robusto := by decide +kernel

end ET.Dasegunda
