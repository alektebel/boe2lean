import LexBOE
/-!
# ET art. 56 — Despido improcedente

Modelado:
* Dinero en céntimos; «mes» = 30 días (aproximación del formalizador).
* El artículo no contiene términos abiertos (ni remisiones a convenio, ni
  cláusulas de razonabilidad/gravedad): `Lectura := Unit`.
* El plazo de cinco días para optar (a1) es una condición de ejercicio sin
  consecuencia propia en el texto; no se formaliza como norma infringible.
-/

namespace ET.A56
open LexBOE

def mes : Nat := 30

/-- Hechos de una situación de despido improcedente. -/
structure Caso where
  despidoImprocedente : Bool := true
  -- a1: opción del empresario
  optaReadmision : Bool := false
  optaIndemnizacion : Bool := false
  indemnizacion : Centimos := 0
  salarioMensual : Centimos := 0
  -- a2: salarios de tramitación
  salariosTramitacionPagados : Bool := false
  encontroOtroEmpleo : Bool := false
  colocacionAnteriorSentencia : Bool := false
  empresarioPruebaPercibido : Bool := false
  -- a4: representante legal o delegado sindical
  representanteLegal : Bool := false
  delegadoSindical : Bool := false
  readmite : Bool := false
  -- a5: plazo y recargo del Estado
  diasHabilesDesdeDemanda : Nat := 0
  salariosPorCuentaEstado : Bool := false
  reclamaDelEstado : Bool := false
  deriving Repr

abbrev Lectura := Unit

def normas (_ : Lectura) : Normas Caso := [
  { id := "1.n1", modalidad := .permiso, destinatario := "el empresario",
    texto := "podrá optar entre la readmisión del trabajador o el abono de una indemnización",
    supuesto := fun s => s.despidoImprocedente,
    conducta := fun s => s.optaReadmision || s.optaIndemnizacion },
  { id := "1.n2", modalidad := .definicion,
    texto := "treinta y tres días de salario por año de servicio, prorrateándose por meses los periodos de tiempo inferiores a un año",
    supuesto := fun s => s.optaIndemnizacion,
    conducta := fun _ => true },
  { id := "1.n3", modalidad := .prohibicion,
    texto := "hasta un máximo de veinticuatro mensualidades",
    supuesto := fun s => s.optaIndemnizacion,
    conducta := fun s => s.indemnizacion > 24 * s.salarioMensual },
  { id := "1.n4", modalidad := .efecto,
    texto := "La opción por la indemnización determinará la extinción del contrato de trabajo",
    supuesto := fun s => s.optaIndemnizacion,
    conducta := fun _ => true },
  { id := "1.n5", modalidad := .definicion,
    texto := "se entenderá producida en la fecha del cese efectivo en el trabajo",
    supuesto := fun s => s.optaIndemnizacion,
    conducta := fun _ => true },

  { id := "2.n1", modalidad := .derecho, destinatario := "el trabajador",
    texto := "el trabajador tendrá derecho a los salarios de tramitación",
    supuesto := fun s => s.optaReadmision,
    conducta := fun s => s.salariosTramitacionPagados },
  { id := "2.n2", modalidad := .definicion,
    texto := "Estos equivaldrán a una cantidad igual a la suma de los salarios dejados de percibir desde la fecha de despido hasta la notificación de la sentencia que declarase la improcedencia o hasta que hubiera encontrado otro empleo",
    supuesto := fun s => s.optaReadmision,
    conducta := fun _ => true },
  -- ref: ET art. 56.2
  { id := "2.n3", modalidad := .efecto, destinatario := "el empresario",
    texto := "para su descuento de los salarios de tramitación",
    supuesto := fun s => s.encontroOtroEmpleo && s.colocacionAnteriorSentencia && s.empresarioPruebaPercibido,
    conducta := fun _ => true },

  { id := "3.n1", modalidad := .efecto,
    texto := "se entiende que procede la primera",
    supuesto := fun s => !s.optaReadmision && !s.optaIndemnizacion,
    conducta := fun _ => true },

  -- NO FORMALIZADO: 4.n1 «la opción corresponderá siempre a este» atribuye la
  -- titularidad de la opción al representante; no es una conducta exigible que
  -- pueda infringirse ni un efecto automático.
  { id := "4.n2", modalidad := .efecto,
    texto := "De no efectuar la opción, se entenderá que lo hace por la readmisión",
    supuesto := fun s => (s.representanteLegal || s.delegadoSindical) && !s.optaReadmision && !s.optaIndemnizacion,
    conducta := fun _ => true },
  { id := "4.n3", modalidad := .obligacion,
    texto := "Cuando la opción, expresa o presunta, sea en favor de la readmisión, esta será obligada",
    supuesto := fun s => s.optaReadmision || ((s.representanteLegal || s.delegadoSindical) && !s.optaReadmision && !s.optaIndemnizacion),
    conducta := fun s => s.readmite },
  -- ref: ET art. 56.2
  { id := "4.n4", modalidad := .derecho, destinatario := "el despedido",
    texto := "tendrá derecho a los salarios de tramitación a los que se refiere el apartado 2",
    supuesto := fun s => s.representanteLegal || s.delegadoSindical,
    conducta := fun s => s.salariosTramitacionPagados },

  -- ref: ET art. 56.2
  { id := "5.n1", modalidad := .permiso, destinatario := "el empresario",
    texto := "el empresario podrá reclamar del Estado el abono de la percepción económica a la que se refiere el apartado 2",
    supuesto := fun s => s.diasHabilesDesdeDemanda > 90,
    conducta := fun s => s.reclamaDelEstado },
  { id := "5.n2", modalidad := .efecto,
    texto := "serán con cargo al mismo las cuotas de la Seguridad Social correspondientes a dichos salarios",
    supuesto := fun s => s.salariosPorCuentaEstado,
    conducta := fun _ => true }
]

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun (_ : Lectura) => conforme (normas ()) s
def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun (_ : Lectura) => (efectos (normas ()) s).contains id

/-! ## Casos de prueba -/

-- Apartado 1
example : veredictoConforme { optaIndemnizacion := true, indemnizacion := 25000, salarioMensual := 1000 } = .contradictorio := by decide +kernel
example : veredictoConforme { optaIndemnizacion := true, indemnizacion := 24000, salarioMensual := 1000 } = .robusto := by decide +kernel
example : veredictoEfecto "1.n4" { optaIndemnizacion := true } = .robusto := by decide +kernel

-- Apartado 2
example : veredictoConforme { optaReadmision := true, salariosTramitacionPagados := false, readmite := true } = .contradictorio := by decide +kernel
example : veredictoConforme { optaReadmision := true, salariosTramitacionPagados := true, readmite := true } = .robusto := by decide +kernel
example : veredictoEfecto "2.n3" { encontroOtroEmpleo := true, colocacionAnteriorSentencia := true, empresarioPruebaPercibido := true } = .robusto := by decide +kernel

-- Apartado 3
example : veredictoEfecto "3.n1" { optaReadmision := false, optaIndemnizacion := false } = .robusto := by decide +kernel
example : veredictoEfecto "3.n1" { optaReadmision := true } = .contradictorio := by decide +kernel
example : veredictoEfecto "3.n1" { optaIndemnizacion := true } = .contradictorio := by decide +kernel

-- Apartado 4
example : veredictoEfecto "4.n2" { representanteLegal := true } = .robusto := by decide +kernel
example : veredictoConforme { representanteLegal := true, readmite := false, salariosTramitacionPagados := false } = .contradictorio := by decide +kernel
example : veredictoConforme { optaReadmision := true, readmite := true, salariosTramitacionPagados := true } = .robusto := by decide +kernel

-- Apartado 5
example : veredictoEfecto "5.n2" { salariosPorCuentaEstado := true } = .robusto := by decide +kernel
example : veredictoEfecto "5.n2" { salariosPorCuentaEstado := false } = .contradictorio := by decide +kernel
example : veredictoConforme { diasHabilesDesdeDemanda := 100, reclamaDelEstado := true } = .robusto := by decide +kernel

end ET.A56

