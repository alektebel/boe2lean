import LexBOE
/-!
# ET art. 92 — Adhesión y extensión

Modelado:
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
-/

namespace ET.A92
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de adhesión o extensión de convenio colectivo. -/
structure Caso where
  -- apartado 1: adhesión a convenio
  partesLegitimadas : Bool := true
  afectadasPorOtro : Bool := false
  comunAcuerdo : Bool := true
  adhesionRealizada : Bool := false
  comunicadoAutoridad : Bool := false
  -- apartado 2: extensión
  ausenciaPartesLegitimadas : Bool := false
  perjuiciosDerivados : Bool := false
  extensionRealizada : Bool := false
  aInstanciaDeParte : Bool := false
  procedimientoTramitado : Bool := false
  duracionProcedimiento : Nat := 0          -- días
  resolucionExpresa : Bool := false
  legitimadosParaIniciar : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a2 «mediante la tramitación del procedimiento que reglamentariamente se determine»:
  ¿el procedimiento seguido es el determinado reglamentariamente? -/
  procedimientoReglamentario : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .permiso, destinatario := "las partes legitimadas para negociar",
    texto := "podrán adherirse, de común acuerdo, a la totalidad de un convenio colectivo en vigor",
    supuesto := fun s => s.partesLegitimadas && !s.afectadasPorOtro && s.comunAcuerdo,
    conducta := fun s => s.adhesionRealizada },
  { id := "1.n2", modalidad := .obligacion, destinatario := "las partes legitimadas para negociar",
    texto := "comunicándolo a la autoridad laboral competente a efectos de registro",
    supuesto := fun s => s.adhesionRealizada,
    conducta := fun s => s.comunicadoAutoridad },
  -- a2
  -- ref: ET art. 82.3 (efectos de la extensión)
  { id := "2.n1", modalidad := .permiso,
    destinatario := "El Ministerio de Empleo y Seguridad Social, o el órgano correspondiente de las comunidades autónomas con competencia en la materia",
    texto := "podrán extender, con los efectos previstos en el artículo 82.3, las disposiciones de un convenio colectivo en vigor a una pluralidad de empresas y trabajadores o a un sector o subsector de actividad",
    supuesto := fun s => s.ausenciaPartesLegitimadas && s.perjuiciosDerivados,
    conducta := fun s => s.extensionRealizada },
  { id := "2.n2", modalidad := .obligacion,
    texto := "La decisión de extensión se adoptará siempre a instancia de parte y mediante la tramitación del procedimiento que reglamentariamente se determine",
    supuesto := fun s => s.extensionRealizada,
    conducta := fun s => s.aInstanciaDeParte && s.procedimientoTramitado && L.procedimientoReglamentario },
  { id := "2.n3", modalidad := .prohibicion,
    texto := "cuya duración no podrá exceder de tres meses",
    supuesto := fun s => s.extensionRealizada,
    conducta := fun s => s.duracionProcedimiento > 3 * mes },
  { id := "2.n4", modalidad := .efecto,
    texto := "teniendo la ausencia de resolución expresa en el plazo establecido efectos desestimatorios de la solicitud",
    supuesto := fun s => s.extensionRealizada && !s.resolucionExpresa && s.duracionProcedimiento > 3 * mes,
    conducta := fun _ => true },
  -- ref: ET art. 87.2 y 3 (legitimación para promover la negociación colectiva)
  { id := "2.n5", modalidad := .derecho,
    destinatario := "quienes se hallen legitimados para promover la negociación colectiva en el ámbito correspondiente conforme a lo dispuesto en el artículo 87.2 y 3",
    texto := "Tendrán capacidad para iniciar el procedimiento de extensión",
    supuesto := fun s => s.legitimadosParaIniciar,
    conducta := fun s => s.extensionRealizada }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-- Adhesión realizada y comunicada a la autoridad laboral: conforme en toda lectura. -/
example : veredictoConforme { adhesionRealizada := true, comunicadoAutoridad := true } = .robusto := by decide +kernel

/-- Adhesión realizada pero no comunicada: infracción de la obligación de comunicar. -/
example : veredictoConforme { adhesionRealizada := true, comunicadoAutoridad := false } = .contradictorio := by decide +kernel

/-- Sin adhesión: no se activa la obligación de comunicar; conforme. -/
example : veredictoConforme { adhesionRealizada := false } = .robusto := by decide +kernel

/-- Sin extensión: las normas del apartado 2 no se activan; conforme. -/
example : veredictoConforme { extensionRealizada := false } = .robusto := by decide +kernel

/-- Extensión con procedimiento de 100 días (> 3 meses): infracción del límite temporal. -/
example : veredictoConforme { extensionRealizada := true, duracionProcedimiento := 100 } = .contradictorio := by decide +kernel

/-- Ausencia de resolución expresa tras 3 meses: se produce el efecto desestimatorio. -/
example : veredictoEfecto "2.n4"
    { extensionRealizada := true, resolucionExpresa := false, duracionProcedimiento := 100 }
    = .robusto := by decide +kernel

/-- Extensión a instancia de parte con procedimiento tramitado dentro del plazo: la conformidad
depende de si el procedimiento es el reglamentariamente determinado. -/
example : veredictoConforme
    { extensionRealizada := true, aInstanciaDeParte := true, procedimientoTramitado := true,
      duracionProcedimiento := 60, resolucionExpresa := true }
    = .interpretativo := by decide +kernel

end ET.A92
