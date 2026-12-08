import LexBOE
/-!
# ET art. 13 — Trabajo a distancia

Modelado:
* El artículo es una sola frase: un permiso dirigido a las personas trabajadoras.
* No hay términos abiertos: la única indeterminación («en los términos previstos en la
  Ley 10/2021») es una remisión a otra ley, que no se formaliza (regla 6). Por eso
  `Lectura := Unit` y los veredictos son siempre robustos o contradictorios.
* El artículo no contiene prohibiciones, obligaciones, nulidades ni efectos: sólo hay un
  permiso, que nunca se infringe (semántica de LexBOE). No puede haber, por tanto, ningún
  caso infractor ni productor de efectos.
-/

namespace ET.A13
open LexBOE

/-- Hechos de una situación de trabajo a distancia. -/
structure Caso where
  prestaTrabajoADistancia : Bool := false
  deriving Repr

-- Sin términos abiertos ni ambigüedades: no hay nada que cuantificar sobre las lecturas.
-- ref: Ley 10/2021, de 9 de julio, de trabajo a distancia
-- NO FORMALIZADO: «en los términos previstos en la Ley 10/2021» es una remisión a una ley
-- externa; su contenido belongs a otro script y aquí se toma como mero comentario.
abbrev Lectura := Unit

def normas (L : Lectura) : Normas Caso := [
  { id := "0.n1", modalidad := .permiso, destinatario := "Las personas trabajadoras",
    texto := "podrán prestar trabajo a distancia en los términos previstos en la Ley 10/2021 de trabajo a distancia",
    supuesto := fun _ => true, conducta := fun s => s.prestaTrabajoADistancia }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoAplica (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => aplica (normas L) n s

/-- Prestar trabajo a distancia: el permiso aplica y, al ser un permiso, no se infringe. -/
example : veredictoConforme { prestaTrabajoADistancia := true } = .robusto := by decide +kernel

/-- No prestar trabajo a distancia: tampoco hay infracción (el permiso no obliga). -/
example : veredictoConforme { prestaTrabajoADistancia := false } = .robusto := by decide +kernel

/-- El permiso de prestar trabajo a distancia aplica en toda situación. -/
example : veredictoAplica { prestaTrabajoADistancia := true } = .robusto := by decide +kernel

end ET.A13
