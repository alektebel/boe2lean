import LexBOE
/-!
# ET art. 2 — Relaciones laborales de carácter especial

Modelado:
* Las letras a) a l) del apartado 1 son definiciones de relaciones laborales especiales;
  la letra h) está derogada y no se formaliza.
* El apartado 2 contiene una única obligación («respetará los derechos básicos reconocidos
  por la Constitución»), cuyo contenido es un término abierto: se cuantifica sobre él.
* «Deportistas profesionales» también contiene un término abierto («profesional»).
-/

namespace ET.A2
open LexBOE

/-- Hechos de una situación: qué tipo de relación laboral se dá y, para el apartado 2,
si la regulación respeta el núcleo de derechos básicos y los adicionales (que sólo cuentan
en la lectura amplia). -/
structure Caso where
  -- a)
  altaDireccion : Bool := false
  incluidoEnArt13c : Bool := false        -- ref: ET art. 1.3.c
  -- b)
  hogarFamiliar : Bool := false
  -- c)
  penadoInstitucionPenitenciaria : Bool := false
  -- d)
  deportista : Bool := false
  -- e)
  artistaArtesEscenicasAudiovisualesMusicales : Bool := false
  actividadTecnicaAuxiliar : Bool := false
  necesariasParaActividadArtistica : Bool := false
  -- f)
  intervencionOperacionesMercantiles : Bool := false
  asumeRiesgoVentura : Bool := false
  -- g)
  trabajadorDiscapacidadCentroEspecial : Bool := false
  -- i)
  menorMedidaInternamiento : Bool := false
  -- j)
  residenciaFormacionEspecialistaSalud : Bool := false
  -- k)
  abogadoDespacho : Bool := false
  -- l)
  trabajoDeclaradoEspecialPorLey : Bool := false
  -- 2
  respetoDerechosBasicos : Bool := false
  respetoDerechosBasicosAdicionales : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a) d) «La de los deportistas profesionales»: ¿qué hace «profesional» a un deportista? -/
  deportistaProfesional : Bool
  /-- 2) «los derechos básicos reconocidos por la Constitución»: ¿el conjunto de derechos
  básicos es amplio (true) o se reduce al núcleo estricto (false)? -/
  derechosBasicosAmplos : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

/-- ¿Alguna de las relaciones del apartado 1? (para el supuesto del apartado 2). -/
def algunaEspecial (L : Lectura) (s : Caso) : Bool :=
  (s.altaDireccion && !s.incluidoEnArt13c)
  || s.hogarFamiliar
  || s.penadoInstitucionPenitenciaria
  || (s.deportista && L.deportistaProfesional)
  || s.artistaArtesEscenicasAudiovisualesMusicales
  || (s.actividadTecnicaAuxiliar && s.necesariasParaActividadArtistica)
  || (s.intervencionOperacionesMercantiles && !s.asumeRiesgoVentura)
  || s.trabajadorDiscapacidadCentroEspecial
  || s.menorMedidaInternamiento
  || s.residenciaFormacionEspecialistaSalud
  || s.abogadoDespacho
  || s.trabajoDeclaradoEspecialPorLey

def normas (L : Lectura) : Normas Caso := [
  -- ref: ET art. 1.3.c (la exclusión se toma como hecho decidable, no se formaliza la norma)
  { id := "1.n1", modalidad := .definicion,
    texto := "La del personal de alta dirección no incluido en el artículo 1.3.c).",
    supuesto := fun s => s.altaDireccion && !s.incluidoEnArt13c,
    conducta := fun _ => true },
  { id := "1.n2", modalidad := .definicion,
    texto := "La del servicio del hogar familiar.",
    supuesto := fun s => s.hogarFamiliar,
    conducta := fun _ => true },
  { id := "1.n3", modalidad := .definicion,
    texto := "La de los penados en las instituciones penitenciarias.",
    supuesto := fun s => s.penadoInstitucionPenitenciaria,
    conducta := fun _ => true },
  { id := "1.n4", modalidad := .definicion,
    texto := "La de los deportistas profesionales.",
    supuesto := fun s => s.deportista && L.deportistaProfesional,
    conducta := fun _ => true },
  { id := "1.n5", modalidad := .definicion,
    texto := "La de las personas artistas que desarrollan su actividad en las artes escénicas, audiovisuales y musicales, así como las personas que realizan actividades técnicas o auxiliares necesarias para el desarrollo de dicha actividad.",
    supuesto := fun s => s.artistaArtesEscenicasAudiovisualesMusicales
      || (s.actividadTecnicaAuxiliar && s.necesariasParaActividadArtistica),
    conducta := fun _ => true },
  { id := "1.n6", modalidad := .definicion,
    texto := "La de las personas que intervengan en operaciones mercantiles por cuenta de uno o más empresarios sin asumir el riesgo y ventura de aquellas.",
    supuesto := fun s => s.intervencionOperacionesMercantiles && !s.asumeRiesgoVentura,
    conducta := fun _ => true },
  { id := "1.n7", modalidad := .definicion,
    texto := "La de los trabajadores con discapacidad que presten sus servicios en los centros especiales de empleo.",
    supuesto := fun s => s.trabajadorDiscapacidadCentroEspecial,
    conducta := fun _ => true },
  -- NO FORMALIZADO: h) (Derogada) — la letra está derogada, no hay regla que formalizar.
  { id := "1.n8", modalidad := .definicion,
    texto := "La de los menores sometidos a la ejecución de medidas de internamiento para el cumplimiento de su responsabilidad penal.",
    supuesto := fun s => s.menorMedidaInternamiento,
    conducta := fun _ => true },
  { id := "1.n9", modalidad := .definicion,
    texto := "La de residencia para la formación de especialistas en Ciencias de la Salud.",
    supuesto := fun s => s.residenciaFormacionEspecialistaSalud,
    conducta := fun _ => true },
  { id := "1.n10", modalidad := .definicion,
    texto := "La de los abogados que prestan servicios en despachos de abogados, individuales o colectivos.",
    supuesto := fun s => s.abogadoDespacho,
    conducta := fun _ => true },
  -- ref: la remisión a «una ley» se toma como hecho decidable `trabajoDeclaradoEspecialPorLey`.
  { id := "1.n11", modalidad := .definicion,
    texto := "Cualquier otro trabajo que sea expresamente declarado como relación laboral de carácter especial por una ley.",
    supuesto := fun s => s.trabajoDeclaradoEspecialPorLey,
    conducta := fun _ => true },
  { id := "2.n1", modalidad := .obligacion, destinatario := "la regulación de dichas relaciones laborales",
    texto := "la regulación de dichas relaciones laborales respetará los derechos básicos reconocidos por la Constitución",
    supuesto := fun s => algunaEspecial L s,
    conducta := fun s =>
      if L.derechosBasicosAmplos
      then s.respetoDerechosBasicos && s.respetoDerechosBasicosAdicionales
      else s.respetoDerechosBasicos }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (normas L).any fun n => n.id == id && aplica (normas L) n s

/-- Servicio del hogar familiar: la definición 1.n2 aplica en toda lectura. -/
example : veredictoAplica "1.n2" { hogarFamiliar := true } = .robusto := by decide +kernel

/-- Alta dirección incluida en el art. 1.3.c: 1.n1 no aplica en ninguna lectura. -/
example : veredictoAplica "1.n1" { altaDireccion := true, incluidoEnArt13c := true } = .contradictorio := by decide +kernel

/-- Deportista: sólo es relación especial si se lee «profesional» en un sentido que lo
alcanza; el veredicto depende de la lectura. -/
example : veredictoAplica "1.n4" { deportista := true } = .interpretativo := by decide +kernel

/-- Intervención mercantil asumiendo el riesgo y ventura: 1.n6 no aplica. -/
example : veredictoAplica "1.n6"
    { intervencionOperacionesMercantiles := true, asumeRiesgoVentura := true }
    = .contradictorio := by decide +kernel

/-- Actividad técnica auxiliar necesaria para la actividad artística: 1.n5 aplica. -/
example : veredictoAplica "1.n5"
    { actividadTecnicaAuxiliar := true, necesariasParaActividadArtistica := true }
    = .robusto := by decide +kernel

/-- Sin relación especial: el apartado 2 no llega a aplicar; conforme en toda lectura. -/
example : veredictoConforme { } = .robusto := by decide +kernel

/-- Regulación que respeta el núcleo de derechos básicos pero no los adicionales:
infringe 2.n1 sólo en la lectura amplia. -/
example : veredictoConforme
    { hogarFamiliar := true, respetoDerechosBasicos := true,
      respetoDerechosBasicosAdicionales := false }
    = .interpretativo := by decide +kernel

/-- Regulación que no respeta ningún derecho básico: infracción de 2.n1 en toda lectura. -/
example : veredictoConforme { hogarFamiliar := true } = .contradictorio := by decide +kernel

/-- Regulación que respeta todos los derechos: conforme en toda lectura. -/
example : veredictoConforme
    { hogarFamiliar := true, respetoDerechosBasicos := true,
      respetoDerechosBasicosAdicionales := true }
    = .robusto := by decide +kernel

end ET.A2
