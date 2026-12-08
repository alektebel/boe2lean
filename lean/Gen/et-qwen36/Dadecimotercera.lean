import LexBOE
/-!
# ET disposición adicional decimotercera — Solución no judicial de conflictos

Modelado:
* El artículo contiene una única regla: un permiso dirigido a quienes son parte en el
  periodo de consultas, para someter su controversia a órganos o procedimientos no
  judiciales, siempre que (i) el convenio aplicable no haya pactado procedimiento y
  (ii) dichos órganos se hayan establecido en el ámbito territorial correspondiente.
* «en el ámbito territorial correspondiente» es un término abierto: un `Bool` de
  `Lectura`; los veredictos cuantifican sobre él.
* «conforme al artículo 83» es una remisión a otro artículo: no se formaliza (ref).
* «de común acuerdo» es un hecho de la situación (`comunAcuerdo`), no un término abierto.
* La única norma es un permiso: ningún caso puede infringirla ni producir efectos; el
  caso «efecto-producente» más próximo es que el permiso aplique (`veredictoAplica`).
-/

namespace ET.Dadecimotercera
open LexBOE

/-- Hechos de una situación de solución no judicial de conflictos. -/
structure Caso where
  /-- «aun no habiéndose pactado en el convenio colectivo aplicable un procedimiento para
  resolver las discrepancias en los periodos de consultas» -/
  convenioSinProcedimiento : Bool := true
  /-- «se hubieran establecido … órganos o procedimientos no judiciales de solución de
  conflictos» (su conformidad con el art. 83 no se formaliza: es una remisión). -/
  organosEstablecidos : Bool := true
  /-- Las partes someten su controversia a dichos órganos. -/
  someterControversia : Bool := false
  /-- La sometimiento se hace «de común acuerdo». -/
  comunAcuerdo : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «en el ámbito territorial correspondiente»: ¿los órganos o procedimientos
  establecidos se hallan en el ámbito territorial correspondiente? -/
  ambitoCorresponde : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

/-- La única regla del artículo: un permiso. -/
def normaPrincipal (L : Lectura) : Norma Caso :=
  { id := "0.n1", modalidad := .permiso,
    destinatario := "quienes sean parte en dichos periodos de consultas",
    -- ref: ET art. 83 («conforme al artículo 83»: remisión, no formalizada)
    supuesto := fun s =>
      s.convenioSinProcedimiento && s.organosEstablecidos && L.ambitoCorresponde,
    conducta := fun s => s.someterControversia && s.comunAcuerdo,
    texto := "podrán someter de común acuerdo su controversia a dichos órganos" }

def normas (L : Lectura) : Normas Caso := [normaPrincipal L]

/-! ## Casos de prueba -/

def veredictoAplica (s : Caso) : Veredicto :=
  veredicto fun L => aplica (normas L) (normaPrincipal L) s

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun L => conforme (normas L) s

def veredictoConducta (s : Caso) : Veredicto :=
  veredicto fun L => (normaPrincipal L).conducta s

/-- Convenio sin procedimiento y órganos establecidos: el permiso aplica sólo si se lee
«ámbito territorial correspondiente» como cubierto por dichos órganos: depende de la
lectura. -/
example : veredictoAplica
    { someterControversia := true, comunAcuerdo := true } = .interpretativo := by decide +kernel

/-- Si el convenio aplicable sí pactó procedimiento, el supuesto nunca se cumple. -/
example : veredictoAplica { convenioSinProcedimiento := false } = .contradictorio := by decide +kernel

/-- Si no se establecieron órganos o procedimientos no judiciales, el supuesto nunca se
cumple. -/
example : veredictoAplica { organosEstablecidos := false } = .contradictorio := by decide +kernel

/-- Un permiso nunca infringe: la situación es conforme en toda lectura, aunque se someta
sin común acuerdo (entonces la conducta del permiso simplemente no se realiza). -/
example : veredictoConforme
    { someterControversia := true, comunAcuerdo := false } = .robusto := by decide +kernel

/-- Sin común acuerdo, la conducta del permiso es falsa en toda lectura. -/
example : veredictoConducta
    { someterControversia := true, comunAcuerdo := false } = .contradictorio := by decide +kernel

/-- Sin sometimiento de controversia, la conducta es falsa en toda lectura y la situación
sigue siendo conforme. -/
example : veredictoConducta { someterControversia := false } = .contradictorio := by decide +kernel

end ET.Dadecimotercera
