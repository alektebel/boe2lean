import LexBOE
/-!
# ET art. 88 — Comisión negociadora

Modelado:
* No hay duraciones ni cuantías; los hechos son la composición y el reparto de la comisión.
* Cada término abierto («en proporción…», «más representativas», «suficiente
  representatividad») es un `Bool` de `Lectura`; los veredictos cuantifican sobre ellos.
* «se entenderá válidamente constituida» se modela como `efecto` (no como `definicion`)
  para que la consecuencia constitutiva sea comprobable y el término abierto sea pertinente.
* Ref: ET art. 87 (legitimados, representatividad, art. 87.3.c).
-/

namespace ET.A88
open LexBOE

/-- Hechos de una situación de comisión negociadora. -/
structure Caso where
  -- a1
  hayReparto : Bool := true
  repartoRespetaDerecho : Bool := true
  desviacionProporcionalidad : Nat := 0
  -- a2, párrafo 1
  sindicatosMayoriaAbsoluta : Bool := false
  empresariosMayoria : Bool := false
  -- a2, párrafo 2
  sectorSinOrganosRepresentacion : Bool := false
  comisionIntegradaPorSindicales : Bool := false
  -- a2, párrafo 3
  sectorSinAsociacionesSuficientes : Bool := false
  comisionIntegradaPorEmpresariales : Bool := false
  -- a2, párrafo 4
  repartoEnProporcionAmbito : Bool := true
  desviacionAmbito : Nat := 0
  -- a3
  partesDesignanComponentes : Bool := true
  mutuoAcuerdo : Bool := false
  designanPresidente : Bool := false
  cuentanAsesores : Bool := false
  -- a4
  convenioSectorial : Bool := false
  miembrosPorParte : Nat := 0
  -- a5
  noEleccionesPresidente : Bool := false
  consignanProcedimientos : Bool := true
  firmanActas : Bool := true
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1 «en proporción a su representatividad»: ¿exige proporción exacta? -/
  proporcionEstricta : Bool
  /-- a2 «más representativas»: ¿las organizaciones sindicales ostentan la condición de más representativas? -/
  ostentanMasRepresentativas : Bool
  /-- a2 «suficiente representatividad»: ¿existen asociaciones empresariales con suficiente representatividad? -/
  suficienteRepresentatividad : Bool
  /-- a2 «en proporción a la representatividad que ostenten las organizaciones sindicales o empresariales en el ámbito territorial de la negociación»: ¿exige proporción exacta? -/
  proporcionAmbitoTerritorial : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].map fun d => ⟨a, b, c, d⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .obligacion, destinatario := "",
    texto := "se efectuará con respeto al derecho de todos los legitimados según el artículo anterior y en proporción a su representatividad",
    supuesto := fun s => s.hayReparto,
    conducta := fun s => s.repartoRespetaDerecho && (if L.proporcionEstricta then s.desviacionProporcionalidad == 0 else true) },
  -- a2 -- ref: ET art. 87
  { id := "2.n1", modalidad := .efecto, destinatario := "",
    texto := "quedará válidamente constituida cuando los sindicatos, federaciones o confederaciones y las asociaciones empresariales a que se refiere el artículo anterior representen como mínimo, respectivamente, a la mayoría absoluta de los miembros de los comités de empresa y delegados de personal, en su caso, y a empresarios que ocupen a la mayoría de los trabajadores afectados por el convenio",
    supuesto := fun s => s.sindicatosMayoriaAbsoluta && s.empresariosMayoria,
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .efecto, destinatario := "",
    texto := "se entenderá válidamente constituida la comisión negociadora cuando la misma esté integrada por las organizaciones sindicales que ostenten la condición de más representativas en el ámbito estatal o de comunidad autónoma",
    supuesto := fun s => s.sectorSinOrganosRepresentacion && s.comisionIntegradaPorSindicales && L.ostentanMasRepresentativas,
    conducta := fun _ => true },
  { id := "2.n3", modalidad := .efecto, destinatario := "",
    texto := "se entenderá válidamente constituida la comisión negociadora cuando la misma esté integrada por las organizaciones empresariales estatales o autonómicas referidas en el párrafo segundo del artículo 87.3.c)",
    supuesto := fun s => s.sectorSinAsociacionesSuficientes && s.comisionIntegradaPorEmpresariales && !L.suficienteRepresentatividad,
    conducta := fun _ => true },
  { id := "2.n4", modalidad := .obligacion, destinatario := "",
    texto := "el reparto de los miembros de la comisión negociadora se efectuará en proporción a la representatividad que ostenten las organizaciones sindicales o empresariales en el ámbito territorial de la negociación",
    supuesto := fun s => s.sectorSinOrganosRepresentacion || s.sectorSinAsociacionesSuficientes,
    conducta := fun s => s.repartoEnProporcionAmbito && (if L.proporcionAmbitoTerritorial then s.desviacionAmbito == 0 else true) },
  -- a3
  { id := "3.n1", modalidad := .permiso, destinatario := "las partes negociadoras",
    texto := "La designación de los componentes de la comisión corresponderá a las partes negociadoras",
    supuesto := fun _ => true, conducta := fun s => s.partesDesignanComponentes },
  { id := "3.n2", modalidad := .permiso, destinatario := "las partes negociadoras",
    texto := "de mutuo acuerdo podrán designar un presidente",
    supuesto := fun s => s.mutuoAcuerdo, conducta := fun s => s.designanPresidente },
  { id := "3.n3", modalidad := .permiso, destinatario := "las partes negociadoras",
    texto := "contar con la asistencia en las deliberaciones de asesores",
    supuesto := fun s => s.mutuoAcuerdo, conducta := fun s => s.cuentanAsesores },
  { id := "3.n4", modalidad := .efecto, destinatario := "los asesores y el presidente",
    texto := "que intervendrán, igual que el presidente, con voz pero sin voto",
    supuesto := fun s => s.designanPresidente || s.cuentanAsesores, conducta := fun _ => true },
  -- a4
  { id := "4.n1", modalidad := .prohibicion, destinatario := "",
    texto := "el número de miembros en representación de cada parte no excederá de quince",
    supuesto := fun s => s.convenioSectorial, conducta := fun s => s.miembrosPorParte > 15 },
  { id := "4.n2", modalidad := .prohibicion, destinatario := "",
    texto := "no se superará el número de trece",
    supuesto := fun s => !s.convenioSectorial, conducta := fun s => s.miembrosPorParte > 13 },
  -- a5
  { id := "5.n1", modalidad := .obligacion, destinatario := "las partes",
    texto := "las partes deberán consignar en el acta de la sesión constitutiva de la comisión los procedimientos a emplear para moderar las sesiones",
    supuesto := fun s => s.noEleccionesPresidente, conducta := fun s => s.consignanProcedimientos },
  { id := "5.n2", modalidad := .obligacion, destinatario := "un representante de cada una de ellas, junto con el secretario",
    texto := "deberá firmar las actas que correspondan a las mismas un representante de cada una de ellas, junto con el secretario",
    supuesto := fun s => s.noEleccionesPresidente, conducta := fun s => s.firmanActas }
]

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

/-- a1: desviación de 5; sólo la lectura estricta la infringe. -/
example : veredictoConforme { repartoRespetaDerecho := true, desviacionProporcionalidad := 5 } = .interpretativo := by decide +kernel

/-- a1: reparto exacto y respetuoso: conforme en toda lectura. -/
example : veredictoConforme { repartoRespetaDerecho := true, desviacionProporcionalidad := 0 } = .robusto := by decide +kernel

/-- a1: no se respeta el derecho de los legitimados: infracción en toda lectura. -/
example : veredictoConforme { repartoRespetaDerecho := false, desviacionProporcionalidad := 0 } = .contradictorio := by decide +kernel

/-- a2.1: mayoría absoluta sindical y mayoría empresarial: la comisión se constituye siempre. -/
example : veredictoEfecto "2.n1" { sindicatosMayoriaAbsoluta := true, empresariosMayoria := true } = .robusto := by decide +kernel

/-- a2.2: sector sin órganos de representación; depende de si son «más representativas». -/
example : veredictoEfecto "2.n2" { sectorSinOrganosRepresentacion := true, comisionIntegradaPorSindicales := true } = .interpretativo := by decide +kernel

/-- a2.3: sector sin asociaciones suficientes; depende de la lectura de «suficiente representatividad». -/
example : veredictoEfecto "2.n3" { sectorSinAsociacionesSuficientes := true, comisionIntegradaPorEmpresariales := true } = .interpretativo := by decide +kernel

/-- a2.4: reparto proporcional exacto en ámbito territorial: conforme. -/
example : veredictoConforme { sectorSinOrganosRepresentacion := true, repartoEnProporcionAmbito := true, desviacionAmbito := 0 } = .robusto := by decide +kernel

/-- a3.4: con presidente designado, los asesores y el presidente intervienen con voz y sin voto. -/
example : veredictoEfecto "3.n4" { designanPresidente := true } = .robusto := by decide +kernel

/-- a3.4: sin presidente ni asesores, el efecto no se produce. -/
example : veredictoEfecto "3.n4" { designanPresidente := false, cuentanAsesores := false } = .contradictorio := by decide +kernel

/-- a3: los permisos (designar presidente, asesores) nunca infringen. -/
example : veredictoConforme { mutuoAcuerdo := true, designanPresidente := true } = .robusto := by decide +kernel

/-- a4.1: convenio sectorial con 16 miembros por parte: excede el límite. -/
example : veredictoConforme { convenioSectorial := true, miembrosPorParte := 16 } = .contradictorio := by decide +kernel

/-- a4.1: 15 miembros exactos: conforme. -/
example : veredictoConforme { convenioSectorial := true, miembrosPorParte := 15 } = .robusto := by decide +kernel

/-- a4.2: convenio no sectorial con 14 miembros: excede el límite de 13. -/
example : veredictoConforme { convenioSectorial := false, miembrosPorParte := 14 } = .contradictorio := by decide +kernel

/-- a5.1: sin presidente y sin consignar procedimientos: infracción. -/
example : veredictoConforme { noEleccionesPresidente := true, consignanProcedimientos := false } = .contradictorio := by decide +kernel

/-- a5: sin presidente pero consignando procedimientos y firmando: conforme. -/
example : veredictoConforme { noEleccionesPresidente := true, consignanProcedimientos := true, firmanActas := true } = .robusto := by decide +kernel

/-- a5.2: sin presidente y sin firmar las actas: infracción. -/
example : veredictoConforme { noEleccionesPresidente := true, consignanProcedimientos := true, firmanActas := false } = .contradictorio := by decide +kernel

end ET.A88
