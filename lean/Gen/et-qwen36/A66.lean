import LexBOE
/-!
# ET art. 66 — Composición

Modelado:
* a1: cada tramo de la escala es una obligación de componer el comité con el número de
  miembros que le corresponde; si el número real no coincide, se infringe.
* a1.f) «De mil en adelante» se solapa con a1.e) «a mil trabajadores» en exactamente
  1000: ambigüedad genuina del texto, cuantificada como `Lectura.milEnAdelanteIncluyeMil`.
* Duraciones en días; «mes» = 30 días (aproximación del formalizador).
* Las pruebas del a1 se hacen sobre un comité que ya cumple el a2 (`casoOk`), para que
  el veredicto refleje sólo la escala.
-/

namespace ET.A66
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de composición y funcionamiento del comité. -/
structure Caso where
  trabajadores : Nat := 0            -- personas trabajadoras representadas
  miembros : Nat := 0                -- miembros que integran el comité
  -- a2
  presidenteElegido : Bool := false
  secretarioElegido : Bool := false
  reglamentoElaborado : Bool := false
  reglamentoContraVieneLey : Bool := false
  copiaRemitidaAutoridad : Bool := false
  copiaRemitidaEmpresa : Bool := false
  diasDesdeUltimaReunion : Nat := 0  -- días
  solicitudTercioMiembros : Bool := false
  solicitudTercioTrabajadores : Bool := false
  reunionPorSolicitud : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- a1.f) «De mil en adelante»: ¿abarca también los exactamente mil trabajadores ya
  comprendidos en a1.e) («a mil trabajadores») o sólo los superiores? El texto solapa
  ambos tramos en 1000. -/
  milEnAdelanteIncluyeMil : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].map fun a => ⟨a⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1. El encabezamiento «El número de miembros del comité de empresa se determinará de
  -- acuerdo con la siguiente escala» se formaliza mediante las normas de tramo.
  { id := "1.n1", modalidad := .obligacion, destinatario := "comité de empresa",
    texto := "De cincuenta a cien trabajadores, cinco.",
    supuesto := fun s => 50 ≤ s.trabajadores && s.trabajadores ≤ 100,
    conducta := fun s => s.miembros == 5 },
  { id := "1.n2", modalidad := .obligacion, destinatario := "comité de empresa",
    texto := "De ciento uno a doscientos cincuenta trabajadores, nueve.",
    supuesto := fun s => 101 ≤ s.trabajadores && s.trabajadores ≤ 250,
    conducta := fun s => s.miembros == 9 },
  { id := "1.n3", modalidad := .obligacion, destinatario := "comité de empresa",
    texto := "De doscientos cincuenta y uno a quinientos trabajadores, trece.",
    supuesto := fun s => 251 ≤ s.trabajadores && s.trabajadores ≤ 500,
    conducta := fun s => s.miembros == 13 },
  { id := "1.n4", modalidad := .obligacion, destinatario := "comité de empresa",
    texto := "De quinientos uno a setecientos cincuenta trabajadores, diecisiete.",
    supuesto := fun s => 501 ≤ s.trabajadores && s.trabajadores ≤ 750,
    conducta := fun s => s.miembros == 17 },
  { id := "1.n5", modalidad := .obligacion, destinatario := "comité de empresa",
    texto := "De setecientos cincuenta y uno a mil trabajadores, veintiuno.",
    supuesto := fun s => 751 ≤ s.trabajadores && s.trabajadores ≤ 1000,
    conducta := fun s => s.miembros == 21 },
  { id := "1.n6", modalidad := .obligacion, destinatario := "comité de empresa",
    texto := "De mil en adelante, dos por cada mil o fracción, con el máximo de setenta y cinco.",
    supuesto := fun s => s.trabajadores > 1000 || (s.trabajadores == 1000 && L.milEnAdelanteIncluyeMil),
    conducta := fun s => s.miembros == min 75 (2 * ((s.trabajadores + 999) / 1000)) },
  -- a2
  { id := "2.n1", modalidad := .obligacion, destinatario := "Los comités de empresa o centro de trabajo",
    texto := "elegirán de entre sus miembros un presidente y un secretario del comité",
    supuesto := fun _ => true,
    conducta := fun s => s.presidenteElegido && s.secretarioElegido },
  { id := "2.n2", modalidad := .obligacion, destinatario := "Los comités de empresa o centro de trabajo",
    texto := "elaborarán su propio reglamento de procedimiento",
    supuesto := fun _ => true,
    conducta := fun s => s.reglamentoElaborado },
  -- ref: «lo dispuesto en la ley» = resto del ordenamiento jurídico (no se formaliza).
  { id := "2.n3", modalidad := .prohibicion,
    texto := "que no podrá contravenir lo dispuesto en la ley",
    supuesto := fun s => s.reglamentoElaborado,
    conducta := fun s => s.reglamentoContraVieneLey },
  -- «a efectos de registro» es una finalidad, no se formaliza.
  { id := "2.n4", modalidad := .obligacion, destinatario := "Los comités de empresa o centro de trabajo",
    texto := "remitiendo copia del mismo a la autoridad laboral, a efectos de registro, y a la empresa",
    supuesto := fun s => s.reglamentoElaborado,
    conducta := fun s => s.copiaRemitidaAutoridad && s.copiaRemitidaEmpresa },
  { id := "2.n5", modalidad := .obligacion, destinatario := "Los comités",
    texto := "Los comités deberán reunirse cada dos meses",
    supuesto := fun _ => true,
    conducta := fun s => s.diasDesdeUltimaReunion ≤ 2 * mes },
  { id := "2.n6", modalidad := .obligacion, destinatario := "Los comités",
    texto := "siempre que lo solicite un tercio de sus miembros o un tercio de los trabajadores representados",
    supuesto := fun s => s.solicitudTercioMiembros || s.solicitudTercioTrabajadores,
    conducta := fun s => s.reunionPorSolicitud }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Situación del a2 plenamente conforme (sirve de base a las pruebas del a1). -/
def casoOk : Caso :=
  { presidenteElegido := true, secretarioElegido := true, reglamentoElaborado := true,
    reglamentoContraVieneLey := false, copiaRemitidaAutoridad := true,
    copiaRemitidaEmpresa := true, diasDesdeUltimaReunion := 30 }

/-- 80 trabajadores, 5 miembros: la escala (tramo a) se cumple en toda lectura. -/
example : veredictoConforme { casoOk with trabajadores := 80, miembros := 5 } = .robusto := by decide +kernel

/-- 80 trabajadores, 6 miembros: infracción del tramo a) en toda lectura. -/
example : veredictoConforme { casoOk with trabajadores := 80, miembros := 6 } = .contradictorio := by decide +kernel

/-- 40 000 trabajadores: 2 × 40 = 80, limitado a 75; con 75 miembros es conforme. -/
example : veredictoConforme { casoOk with trabajadores := 40000, miembros := 75 } = .robusto := by decide +kernel

/-- …y con 76 miembros se infringe el tope en toda lectura. -/
example : veredictoConforme { casoOk with trabajadores := 40000, miembros := 76 } = .contradictorio := by decide +kernel

/-- 1001 trabajadores: 2 × 2 = 4 miembros; conforme en toda lectura. -/
example : veredictoConforme { casoOk with trabajadores := 1001, miembros := 4 } = .robusto := by decide +kernel

/-- Exactamente 1000 trabajadores con 21 miembros: conforme si «de mil en adelante»
empieza tras el tramo e), infractor si lo incluye (exigiría 2). -/
example : veredictoConforme { casoOk with trabajadores := 1000, miembros := 21 } = .interpretativo := by decide +kernel

/-- Comité plenamente conforme: robusto. -/
example : veredictoConforme casoOk = .robusto := by decide +kernel

/-- Sin presidente elegido se infringe 2.n1. -/
example : veredictoConforme { casoOk with presidenteElegido := false } = .contradictorio := by decide +kernel

/-- Reglamento que contraviene la ley: infracción de la prohibición 2.n3. -/
example : veredictoConforme { casoOk with reglamentoContraVieneLey := true } = .contradictorio := by decide +kernel

/-- 90 días (> 2 meses) sin reunión: infracción de 2.n5. -/
example : veredictoConforme { casoOk with diasDesdeUltimaReunion := 90 } = .contradictorio := by decide +kernel

/-- Solicitud de un tercio de los trabajadores sin reunión posterior: infracción de 2.n6. -/
example : veredictoConforme { casoOk with solicitudTercioTrabajadores := true } = .contradictorio := by decide +kernel

end ET.A66

