import LexBOE
/-!
# ET art. 61 — Participación

Modelado:
* Artículo único, sin términos abiertos: `Lectura := Unit`.
* «De conformidad con lo dispuesto en el artículo 4» es una referencia a otro artículo
  (ref: ET art. 4); su contenido no se formaliza, sólo se toma como un hecho del `Caso`.
* «sin perjuicio de otras formas de participación» es una cláusula de reserva sin
  contenido regulatorio propio: no se formaliza (véase el comentario en `normas`).
-/

namespace ET.A61
open LexBOE

abbrev Lectura := Unit

/-- Hechos de una situación de participación. -/
structure Caso where
  /-- «De conformidad con lo dispuesto en el artículo 4»: la situación se ajusta a lo
  dispuesto en el art. 4 (referencia no formalizada). -/
  conformeArticulo4 : Bool := true
  /-- La persona trabajadora participa en la empresa a través de los órganos de
  representación regulados en este título. -/
  participa : Bool := false
  deriving Repr

def normas (L : Lectura) : Normas Caso := [
  -- ref: ET art. 4 («De conformidad con lo dispuesto en el artículo 4»).
  -- ref: ET título III («los órganos de representación regulados en este título»).
  -- NO FORMALIZADO: «sin perjuicio de otras formas de participación» es una cláusula de
  -- reserva: no establece obligación, prohibición, permiso, derecho, nulidad ni efecto
  -- concreto, sólo anuncia la coexistencia de otras formas de participación.
  { id := "0.n1", modalidad := .derecho, destinatario := "los trabajadores",
    texto := "los trabajadores tienen derecho a participar en la empresa a través de los órganos de representación regulados en este título",
    supuesto := fun s => s.conformeArticulo4,
    conducta := fun s => s.participa }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Participación efectiva y conforme al art. 4: el derecho se satisface. -/
example : veredictoConforme { participa := true } = .robusto := by decide +kernel

/-- Conforme al art. 4 pero sin participación: se infringe el derecho en toda lectura. -/
example : veredictoConforme { participa := false } = .contradictorio := by decide +kernel

/-- Sin conformidad con el art. 4: el supuesto del derecho no se cumple y hay conformidad. -/
example : veredictoConforme { conformeArticulo4 := false } = .robusto := by decide +kernel

end ET.A61
