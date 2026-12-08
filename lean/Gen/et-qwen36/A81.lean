import LexBOE
/-!
# ET art. 81 — Locales y tablón de anuncios

Modelado:
* Cada término abierto es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* No hay duraciones ni cuantías en este artículo.
* ref: ET arts. 62 y ss. (delegados de personal y comité de empresa).
* ref: LO 3/1995, de Inspección de Trabajo y Seguridad Social.
-/

namespace ET.A81
open LexBOE

/-- Hechos de una situación de locales y tablón de anuncios. -/
structure Caso where
  hayEmpresaOCentro : Bool := true
  localPuesto : Bool := false
  tablonesPuestos : Bool := false
  contratistaSubcontratista : Bool := false
  centroComunContinuado : Bool := false
  usoDeLocales : Bool := false
  informeInspeccion : Bool := false
  autoridadResuelve : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «un local adecuado»: ¿el local es adecuado? -/
  localAdecuado : Bool
  /-- «siempre que sus características lo permitan»: ¿lo permiten las características? -/
  caracteristicasPermiten : Bool
  /-- «en los términos que acuerden con la empresa»: ¿el uso se hace en los términos acordados? -/
  terminosAcordados : Bool
  /-- «Las posibles discrepancias»: ¿existen discrepancias que resolver? -/
  discrepancias : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  { id := "n1", modalidad := .obligacion, destinatario := "la empresa o el centro de trabajo",
    texto := "se pondrá a disposición de los delegados de personal o del comité de empresa un local adecuado en el que puedan desarrollar sus actividades y comunicarse con los trabajadores, así como uno o varios tablones de anuncios",
    supuesto := fun s => s.hayEmpresaOCentro && L.caracteristicasPermiten,
    conducta := fun s => s.localPuesto && s.tablonesPuestos && L.localAdecuado },
  { id := "n2", modalidad := .permiso,
    destinatario := "la representación legal de los trabajadores de las empresas contratistas y subcontratistas",
    texto := "podrán hacer uso de dichos locales en los términos que acuerden con la empresa",
    supuesto := fun s => s.contratistaSubcontratista && s.centroComunContinuado,
    conducta := fun s => s.usoDeLocales && L.terminosAcordados },
  { id := "n3", modalidad := .obligacion, destinatario := "la autoridad laboral",
    texto := "Las posibles discrepancias se resolverán por la autoridad laboral, previo informe de la Inspección de Trabajo y Seguridad Social",
    supuesto := fun s => L.discrepancias && s.informeInspeccion,
    conducta := fun s => s.autoridadResuelve }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-! ## Casos de prueba -/

/-- Sin empresa ni centro de trabajo: no cabe obligación de local ni tablones. -/
example : veredictoConforme { hayEmpresaOCentro := false } = .robusto := by decide +kernel

/-- Empresa sin local ni tablones: la infracción depende de que las características «lo permitan». -/
example : veredictoConforme { localPuesto := false, tablonesPuestos := false } = .interpretativo := by decide +kernel

/-- Local y tablones puestos: la conformidad depende de si el local es «adecuado». -/
example : veredictoConforme { localPuesto := true, tablonesPuestos := true } = .interpretativo := by decide +kernel

/-- Contratista con centro común que hace uso de los locales: permiso, nunca infracción.
Se aísla n2 desactivando la obligación general (n1). -/
example : veredictoConforme
    { hayEmpresaOCentro := false, contratistaSubcontratista := true,
      centroComunContinuado := true, usoDeLocales := true } = .robusto := by decide +kernel

/-- Discrepancias con informe de la Inspección pero sin resolución: depende de si hay
«posibles discrepancias». -/
example : veredictoConforme
    { hayEmpresaOCentro := false, informeInspeccion := true, autoridadResuelve := false }
    = .interpretativo := by decide +kernel

/-- Discrepancias resueltas por la autoridad laboral con informe previo: conforme. -/
example : veredictoConforme
    { hayEmpresaOCentro := false, informeInspeccion := true, autoridadResuelve := true }
    = .robusto := by decide +kernel

/-- Sin informe de la Inspección: no hay obligación de resolver. -/
example : veredictoConforme
    { hayEmpresaOCentro := false, informeInspeccion := false, autoridadResuelve := false }
    = .robusto := by decide +kernel

end ET.A81
