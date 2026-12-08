import LexBOE
/-!
# ET art. 20 bis — Derechos a la intimidad en el entorno digital y a la desconexión

Modelado:
* El artículo es un párrafo único con tres derechos (modalidad `derecho`): intimidad en el
  uso de los dispositivos digitales, desconexión digital e intimidad frente a la
  videovigilancia y la geolocalización.
* La remisión «en los términos establecidos en la legislación vigente en materia de
  protección de datos personales y garantía de los derechos digitales» es un término
  abierto: su contenido concreto no se formaliza (ref: Reglamento (UE) 2016/679 (RGPD);
  LO 3/2018), sólo se cuantifica sobre él con un `Bool` de `Lectura`.
-/

namespace ET.A2_2
open LexBOE

/-- Hechos de una situación relativa a la intimidad y la desconexión digital. -/
structure Caso where
  /-- El empleador pone dispositivos digitales a disposición de la persona trabajadora. -/
  dispositivosDisponibles : Bool := true
  /-- La intimidad se respeta en el uso de esos dispositivos. -/
  intimidadEnUso : Bool := true
  /-- Se respeta el derecho a la desconexión digital. -/
  desconexionRespetada : Bool := true
  /-- Hay uso de dispositivos de videovigilancia o de geolocalización. -/
  videovigilanciaOGeolocalizacion : Bool := false
  /-- La intimidad se respeta frente a ese uso. -/
  intimidadFrenteVigilancia : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «en los términos establecidos en la legislación vigente en materia de protección de
  datos personales y garantía de los derechos digitales»: ¿el uso de videovigilancia o de
  geolocalización se ajusta a los términos que fija esa legislación? -/
  terminosLegales : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "tienen derecho a la intimidad en el uso de los dispositivos digitales puestos a su disposición por el empleador",
    supuesto := fun s => s.dispositivosDisponibles,
    conducta := fun s => s.intimidadEnUso },
  { id := "n2", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "a la desconexión digital",
    supuesto := fun _ => true,
    conducta := fun s => s.desconexionRespetada },
  -- ref: Reglamento (UE) 2016/679 (RGPD); LO 3/2018. La remisión a la legislación vigente
  -- es un término abierto: el derecho se respeta sólo si, además de respetarse la intimidad
  -- de hecho, el uso se ajusta a los términos que fija esa legislación. No se resuelve.
  { id := "n3", modalidad := .derecho, destinatario := "Los trabajadores",
    texto := "a la intimidad frente al uso de dispositivos de videovigilancia y geolocalización en los términos establecidos en la legislación vigente en materia de protección de datos personales y garantía de los derechos digitales",
    supuesto := fun s => s.videovigilanciaOGeolocalizacion,
    conducta := fun s => s.intimidadFrenteVigilancia && L.terminosLegales }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoInfringe (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (infracciones (normas L) s).contains id

/-- Todos los derechos respetados: conforme en toda lectura. -/
example : veredictoConforme
    { dispositivosDisponibles := true, intimidadEnUso := true, desconexionRespetada := true,
      videovigilanciaOGeolocalizacion := false, intimidadFrenteVigilancia := true }
    = .robusto := by decide +kernel

/-- Se vulnera la desconexión digital: infracción en toda lectura. -/
example : veredictoConforme { desconexionRespetada := false } = .contradictorio := by decide +kernel

/-- Se vulnera la intimidad en el uso de los dispositivos: infracción en toda lectura. -/
example : veredictoConforme { intimidadEnUso := false } = .contradictorio := by decide +kernel

/-- Hay geolocalización y la intimidad se respeta de hecho, pero el derecho n3 sólo está a
salvo si el uso se ajusta a la legislación: depende de la lectura de la remisión. -/
example : veredictoConforme
    { videovigilanciaOGeolocalizacion := true, intimidadFrenteVigilancia := true }
    = .interpretativo := by decide +kernel

/-- Geolocalización sin respeto a la intimidad: la conducta de n3 es falsa en ambas
lecturas, así que el derecho se infringe siempre (veredicto robusto). -/
example : veredictoInfringe "n3"
    { videovigilanciaOGeolocalizacion := true, intimidadFrenteVigilancia := false }
    = .robusto := by decide +kernel

/-- …y con la intimidad respetada, la infracción de n3 depende de la lectura. -/
example : veredictoInfringe "n3"
    { videovigilanciaOGeolocalizacion := true, intimidadFrenteVigilancia := true }
    = .interpretativo := by decide +kernel

end ET.A2_2
