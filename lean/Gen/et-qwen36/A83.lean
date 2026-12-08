import LexBOE
/-!
# ET art. 83 — Unidades de negociación

Modelado:
* Términos abiertos: «más representativas» (a2) y «legitimación necesaria» (a2).
* Los permisos y definiciones nunca infringen; los efectos se producen cuando aplica su
  supuesto y se cumple la conducta.
* No hay prohibiciones ni obligaciones en el texto, por lo que `conforme` es siempre
  verdadero; los casos de prueba se centran en los efectos y en la dependencia de la lectura.
-/

namespace ET.A83
open LexBOE

structure Caso where
  -- a1
  hayConvenioColectivo : Bool := false
  ambitoAcordadoPorPartes : Bool := false
  -- a2
  caracterEstatatalOAutonomico : Bool := false
  hayAcuerdoInterprofesional : Bool := false
  establecenClausulasEstructura : Bool := false
  hayConvenioSectorial : Bool := false
  ambitoEstatalOAutonomico : Bool := false
  pactanClausulas : Bool := false
  -- a3
  elaboranAcuerdosMateriasConcretas : Bool := false
  tratamientoConvenioColectivo : Bool := false
  deriving Repr

structure Lectura where
  /-- a2 «Las organizaciones sindicales y asociaciones empresariales más representativas»:
  ¿qué organizaciones son «más representativas»? -/
  masRepresentativas : Bool
  /-- a2 «aquellos sindicatos y asociaciones empresariales que cuenten con la legitimación
  necesaria»: ¿se tiene la legitimación necesaria? -/
  legitimacionNecesaria : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .efecto,
    texto := "Los convenios colectivos tendrán el ámbito de aplicación que las partes acuerden",
    supuesto := fun s => s.hayConvenioColectivo,
    conducta := fun s => s.ambitoAcordadoPorPartes },
  { id := "n2", modalidad := .permiso,
    destinatario := "Las organizaciones sindicales y asociaciones empresariales más representativas, de carácter estatal o de comunidad autónoma",
    texto := "podrán establecer, mediante acuerdos interprofesionales, cláusulas sobre la estructura de la negociación colectiva",
    supuesto := fun s => L.masRepresentativas && s.caracterEstatatalOAutonomico && s.hayAcuerdoInterprofesional,
    conducta := fun s => s.establecenClausulasEstructura },
  { id := "n3", modalidad := .permiso,
    destinatario := "aquellos sindicatos y asociaciones empresariales que cuenten con la legitimación necesaria",
    texto := "podrán igualmente pactarse en convenios o acuerdos colectivos sectoriales, de ámbito estatal o autonómico, por aquellos sindicatos y asociaciones empresariales que cuenten con la legitimación necesaria",
    supuesto := fun s => s.hayConvenioSectorial && s.ambitoEstatalOAutonomico && L.legitimacionNecesaria,
    conducta := fun s => s.pactanClausulas },
  -- ref: ET art. 83.2 (legitimación necesaria)
  { id := "n4", modalidad := .permiso,
    destinatario := "Dichas organizaciones de trabajadores y empresarios",
    texto := "podrán igualmente elaborar acuerdos sobre materias concretas",
    supuesto := fun s => L.masRepresentativas && s.caracterEstatatalOAutonomico,
    conducta := fun s => s.elaboranAcuerdosMateriasConcretas },
  { id := "n5", modalidad := .efecto,
    texto := "tendrán el tratamiento de esta ley para los convenios colectivos",
    supuesto := fun s => (L.masRepresentativas && s.caracterEstatatalOAutonomico && s.elaboranAcuerdosMateriasConcretas) || s.hayAcuerdoInterprofesional,
    conducta := fun s => s.tratamientoConvenioColectivo }
  -- ref: ET (tratamiento de los acuerdos como convenios colectivos)
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- Apartado 1
example : veredictoEfecto "n1" { hayConvenioColectivo := true, ambitoAcordadoPorPartes := true } = .robusto := by decide +kernel
example : veredictoEfecto "n1" { hayConvenioColectivo := true, ambitoAcordadoPorPartes := false } = .contradictorio := by decide +kernel
example : veredictoEfecto "n1" { hayConvenioColectivo := false } = .contradictorio := by decide +kernel

-- Apartado 2
example : veredictoConforme { caracterEstatatalOAutonomico := true, hayAcuerdoInterprofesional := true, establecenClausulasEstructura := true } = .robusto := by decide +kernel
example : veredictoConforme { hayConvenioSectorial := true, ambitoEstatalOAutonomico := true, pactanClausulas := true } = .robusto := by decide +kernel
example : veredictoConforme { } = .robusto := by decide +kernel

-- Apartado 3
example : veredictoEfecto "n5" { caracterEstatatalOAutonomico := true, elaboranAcuerdosMateriasConcretas := true, tratamientoConvenioColectivo := true } = .interpretativo := by decide +kernel
example : veredictoEfecto "n5" { hayAcuerdoInterprofesional := true, tratamientoConvenioColectivo := true } = .robusto := by decide +kernel
example : veredictoEfecto "n5" { } = .contradictorio := by decide +kernel

end ET.A83
