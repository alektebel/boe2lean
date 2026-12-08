import LexBOE
/-!
# ET disposición adicional vigesimosexta — Acceso de la TGSS, el SEPE y la Inspección
de Trabajo y Seguridad Social a los datos de los expedientes de regulación temporal
de empleo (ERTE).

Modelado:
* El artículo contiene una única regla: un derecho de acceso («tendrán acceso»).
* Términos abiertos cuantificados en `Lectura`:
  - «a través de los procedimientos automatizados que se establezcan» (remisión a
    procedimientos futuros, indeterminados): ¿el derecho sólo cabe por procedimientos
    ya establecidos o existe con independencia de ellos?
  - «todos los datos necesarios» (término vago): ¿sentido amplio (todos los datos
    enumerados) o restringido (identificación y tipo del expediente)?
* No hay duraciones ni cuantías, así que no se definen `mes` ni dinero.
-/

namespace ET.Da_5
open LexBOE

/-- Hechos de una situación de acceso a datos de un expediente de regulación temporal
de empleo. -/
structure Caso where
  hayExpediente : Bool := true                 -- existe expediente de ERTE
  entidadSolicitante : Bool := true            -- quien accede es TGSS, SEPE o Inspección
  procedimientosEstablecidos : Bool := true    -- existen procedimientos automatizados
  accesoConcedido : Bool := false              -- se ha dado acceso a la entidad
  datosIdentificacionFacilitados : Bool := false -- identificación y tipo del expediente
  restoDatosFacilitados : Bool := false        -- empresa, personas trabajadoras, tipo de
                                               -- medida, período y porcentaje máximo
  deriving Repr

/-- Términos abiertos: uno por aparición. -/
structure Lectura where
  /-- «a través de los procedimientos automatizados que se establezcan»: ¿el derecho de
  acceso sólo cabe a través de procedimientos ya establecidos (true) o existe con
  independencia de ellos (false)? -/
  procedimientosExigidos : Bool
  /-- «todos los datos necesarios»: ¿sentido amplio, todos los datos enumerados (true),
  o restringido a la identificación y tipo del expediente (false)? -/
  lecturaAmpliaDatos : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].map fun b => ⟨a, b⟩

def normas (L : Lectura) : Normas Caso := [
  -- Regla única del artículo: derecho de acceso de los tres órganos.
  -- Se infringe cuando aplica el supuesto y no se concede el acceso completo.
  { id := "0.n1", modalidad := .derecho,
    destinatario := "La Tesorería General de la Seguridad Social, el Servicio Público de Empleo Estatal y la Inspección de Trabajo y Seguridad Social",
    texto := "tendrán acceso, a través de los procedimientos automatizados que se establezcan, a todos los datos necesarios",
    supuesto := fun s => s.hayExpediente && s.entidadSolicitante &&
      (!L.procedimientosExigidos || s.procedimientosEstablecidos),
    conducta := fun s => s.accesoConcedido &&
      (if L.lecturaAmpliaDatos
         then s.datosIdentificacionFacilitados && s.restoDatosFacilitados
         else s.datosIdentificacionFacilitados) }
]

/-! ## Casos de prueba -/

def veredictoConforme (s : Caso) : Veredicto := veredicto fun L => conforme (normas L) s

/-- Expediente, entidad solicitante, procedimientos ya establecidos y sin acceso:
infracción en toda lectura. -/
example : veredictoConforme
    { accesoConcedido := false, procedimientosEstablecidos := true }
    = .contradictorio := by decide +kernel

/-- Acceso completo (todos los datos facilitados): conforme en toda lectura. -/
example : veredictoConforme
    { accesoConcedido := true, datosIdentificacionFacilitados := true,
      restoDatosFacilitados := true, procedimientosEstablecidos := true }
    = .robusto := by decide +kernel

/-- Acceso concedido pero sin datos de identificación: infracción en toda lectura. -/
example : veredictoConforme
    { accesoConcedido := true, datosIdentificacionFacilitados := false,
      procedimientosEstablecidos := true }
    = .contradictorio := by decide +kernel

/-- Sólo identificación facilitada: infracción bajo la lectura amplia de «todos los
datos necesarios», conformidad bajo la restringida. -/
example : veredictoConforme
    { accesoConcedido := true, datosIdentificacionFacilitados := true,
      restoDatosFacilitados := false, procedimientosEstablecidos := true }
    = .interpretativo := by decide +kernel

/-- Sin procedimientos automatizados establecidos y sin acceso: conforme si el derecho
exige procedimientos previos, infracción si existe con independencia de ellos. -/
example : veredictoConforme
    { accesoConcedido := false, procedimientosEstablecidos := false }
    = .interpretativo := by decide +kernel

/-- Sin expediente de ERTE: el supuesto nunca se cumple, conforme en toda lectura. -/
example : veredictoConforme { hayExpediente := false } = .robusto := by decide +kernel

/-- Quien solicita el acceso no es ninguno de los tres órganos: conforme en toda
lectura. -/
example : veredictoConforme { entidadSolicitante := false } = .robusto := by decide +kernel

end ET.Da_5
