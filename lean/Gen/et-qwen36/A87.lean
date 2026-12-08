import LexBOE
/-!
# ET art. 87 — Legitimación

Modelado:
* Sin duraciones ni dinero; los umbrales porcentuales se codifican como `Nat` (porcentaje).
* Cada término abierto («perfil profesional específico», «más representativos»,
  «en sus respectivos ámbitos», «la suficiente representatividad») es un `Bool` de
  `Lectura`; los veredictos cuantifican sobre ellos.
* Las reglas de legitimación son permisos/derechos/efectos/definiciones; no hay
  prohibiciones ni nulidades en el texto.
-/

namespace ET.A87
open LexBOE

/-- Hechos de una situación de legitimación para negociar convenio colectivo. -/
structure Caso where
  -- tipo de convenio
  convenioEmpresaOInferior : Bool := false
  convenioSectorial : Bool := false
  convenioEstatal : Bool := false
  convenioGrupoEmpresas : Bool := false
  convenioGrupoTrabajadores : Bool := false
  -- a1: representación de los trabajadores
  comiteExiste : Bool := false
  delegadosExiste : Bool := false
  seccionesExiste : Bool := false
  seccionesSumenMayoria : Bool := false
  seccionesAcuerdan : Bool := false
  seccionesDesignadasMayoritariamente : Bool := false
  -- a2: sindicatos en convenios sectoriales
  organizacionesAfiliadas : Bool := false
  convenioNoTrasciende : Bool := false
  pctMiembrosComites : Nat := 0
  -- a3: empresarios
  pctEmpresarios : Nat := 0
  pctTrabajadores : Nat := 0
  pctEstatal : Nat := 0
  pctAutonomico : Nat := 0
  -- a4: ámbito estatal
  sindicatoCCAARepresentativo : Bool := false
  asociacionesReuneDA6 : Bool := false
  -- a5: comisión negociadora
  reuneRequisitoLegitimacion : Bool := false
  formaParteComision : Bool := false
  deriving Repr

/-- Términos abiertos: uno por aparición textual. -/
structure Lectura where
  /-- a1.4 «un grupo de trabajadores con perfil profesional específico» -/
  perfilEspecifico : Bool
  /-- a2.a «más representativos a nivel estatal» -/
  masRepresentativoEstatal : Bool
  /-- a2.a «en sus respectivos ámbitos» (organizaciones afiliadas) -/
  respectivosAmbitosEstatal : Bool
  /-- a2.b «más representativos a nivel de comunidad autónoma» -/
  masRepresentativoAutonomico : Bool
  /-- a2.b «en sus respectivos ámbitos» -/
  respectivosAmbitosAutonomico : Bool
  /-- a3 «la suficiente representatividad» -/
  haySuficienteRepresentatividad : Bool
  deriving Repr

instance : Enumerable Lectura where
  todos := [true, false].flatMap fun a => [true, false].flatMap fun b =>
    [true, false].flatMap fun c => [true, false].flatMap fun d =>
    [true, false].flatMap fun e => [true, false].map fun f => ⟨a, b, c, d, e, f⟩

def normas (L : Lectura) : Normas Caso := [
  -- a1
  { id := "1.n1", modalidad := .permiso,
    destinatario := "el comité de empresa, los delegados de personal, en su caso, o las secciones sindicales",
    texto := "estarán legitimados para negociar en los convenios de empresa y de ámbito inferior, el comité de empresa, los delegados de personal, en su caso, o las secciones sindicales si las hubiere que, en su conjunto, sumen la mayoría de los miembros del comité",
    supuesto := fun s => s.convenioEmpresaOInferior &&
      (s.comiteExiste || s.delegadosExiste || (s.seccionesExiste && s.seccionesSumenMayoria)),
    conducta := fun _ => true },
  { id := "1.n2", modalidad := .efecto, destinatario := "las secciones sindicales",
    texto := "La intervención en la negociación corresponderá a las secciones sindicales cuando estas así lo acuerden, siempre que sumen la mayoría de los miembros del comité de empresa o entre los delegados de personal",
    supuesto := fun s => s.convenioEmpresaOInferior && s.seccionesAcuerdan && s.seccionesSumenMayoria,
    conducta := fun _ => true },
  -- ref: ET art. 87.2
  { id := "1.n3", modalidad := .definicion,
    texto := "la legitimación para negociar en representación de los trabajadores será la que se establece en el apartado 2 para la negociación de los convenios sectoriales",
    supuesto := fun s => s.convenioGrupoEmpresas,
    conducta := fun _ => true },
  { id := "1.n4", modalidad := .permiso, destinatario := "las secciones sindicales",
    texto := "estarán legitimadas para negociar las secciones sindicales que hayan sido designadas mayoritariamente por sus representados a través de votación personal, libre, directa y secreta",
    supuesto := fun s => s.convenioGrupoTrabajadores && L.perfilEspecifico && s.seccionesDesignadasMayoritariamente,
    conducta := fun _ => true },
  -- a2
  { id := "2.n1", modalidad := .derecho, destinatario := "Los sindicatos",
    texto := "Los sindicatos que tengan la consideración de más representativos a nivel estatal, así como, en sus respectivos ámbitos, las organizaciones sindicales afiliadas, federadas o confederadas a los mismos",
    supuesto := fun s => s.convenioSectorial &&
      (L.masRepresentativoEstatal || (s.organizacionesAfiliadas && L.respectivosAmbitosEstatal)),
    conducta := fun _ => true },
  { id := "2.n2", modalidad := .derecho, destinatario := "Los sindicatos",
    texto := "Los sindicatos que tengan la consideración de más representativos a nivel de comunidad autónoma respecto de los convenios que no trasciendan de dicho ámbito territorial, así como, en sus respectivos ámbitos, las organizaciones sindicales afiliadas, federadas o confederadas a los mismos",
    supuesto := fun s => s.convenioSectorial && s.convenioNoTrasciende &&
      (L.masRepresentativoAutonomico || (s.organizacionesAfiliadas && L.respectivosAmbitosAutonomico)),
    conducta := fun _ => true },
  -- «ámbito geográfico y funcional» se da por satisfecho en el caso de prueba.
  { id := "2.n3", modalidad := .derecho, destinatario := "Los sindicatos",
    texto := "Los sindicatos que cuenten con un mínimo del diez por ciento de los miembros de los comités de empresa o delegados de personal en el ámbito geográfico y funcional al que se refiera el convenio",
    supuesto := fun s => s.convenioSectorial && s.pctMiembrosComites ≥ 10,
    conducta := fun _ => true },
  -- a3
  { id := "3.n1", modalidad := .permiso, destinatario := "el propio empresario",
    texto := "En los convenios de empresa o ámbito inferior, el propio empresario",
    supuesto := fun s => s.convenioEmpresaOInferior,
    conducta := fun _ => true },
  { id := "3.n2", modalidad := .permiso, destinatario := "la representación de dichas empresas",
    texto := "En los convenios de grupo de empresas y en los que afecten a una pluralidad de empresas vinculadas por razones organizativas o productivas y nominativamente identificadas en su ámbito de aplicación, la representación de dichas empresas",
    supuesto := fun s => s.convenioGrupoEmpresas,
    conducta := fun _ => true },
  -- ref: ET art. 1.2
  { id := "3.n3", modalidad := .permiso, destinatario := "las asociaciones empresariales",
    texto := "las asociaciones empresariales que en el ámbito geográfico y funcional del convenio cuenten con el diez por ciento de los empresarios, en el sentido del artículo 1.2, y siempre que estas den ocupación a igual porcentaje de los trabajadores afectados",
    supuesto := fun s => s.convenioSectorial && s.pctEmpresarios ≥ 10 && s.pctTrabajadores ≥ 10,
    conducta := fun _ => true },
  { id := "3.n4", modalidad := .permiso, destinatario := "aquellas asociaciones empresariales",
    texto := "aquellas asociaciones empresariales que en dicho ámbito den ocupación al quince por ciento de los trabajadores afectados",
    supuesto := fun s => s.convenioSectorial && s.pctTrabajadores ≥ 15,
    conducta := fun _ => true },
  { id := "3.n5", modalidad := .permiso, destinatario := "las asociaciones empresariales de ámbito estatal",
    texto := "estarán legitimadas para negociar los correspondientes convenios colectivos de sector las asociaciones empresariales de ámbito estatal que cuenten con el diez por ciento o más de las empresas o trabajadores en el ámbito estatal",
    supuesto := fun s => s.convenioSectorial && !L.haySuficienteRepresentatividad && s.pctEstatal ≥ 10,
    conducta := fun _ => true },
  { id := "3.n6", modalidad := .permiso, destinatario := "las asociaciones empresariales de comunidad autónoma",
    texto := "así como las asociaciones empresariales de comunidad autónoma que cuenten en esta con un mínimo del quince por ciento de las empresas o trabajadores",
    supuesto := fun s => s.convenioSectorial && !L.haySuficienteRepresentatividad && s.pctAutonomico ≥ 15,
    conducta := fun _ => true },
  -- a4
  -- ref: LO 11/1985 art. 7.1
  { id := "4.n1", modalidad := .permiso, destinatario := "los sindicatos de comunidad autónoma",
    texto := "estarán legitimados en los convenios de ámbito estatal los sindicatos de comunidad autónoma que tengan la consideración de más representativos conforme a lo previsto en el artículo 7.1 de la Ley Orgánica 11/1985, de 2 de agosto, de Libertad Sindical",
    supuesto := fun s => s.convenioEstatal && s.sindicatoCCAARepresentativo,
    conducta := fun _ => true },
  -- ref: ET disp. ad. 6ª
  { id := "4.n2", modalidad := .permiso, destinatario := "las asociaciones empresariales de la comunidad autónoma",
    texto := "las asociaciones empresariales de la comunidad autónoma que reúnan los requisitos señalados en la disposición adicional sexta de la presente ley",
    supuesto := fun s => s.convenioEstatal && s.asociacionesReuneDA6,
    conducta := fun _ => true },
  -- a5
  { id := "5.n1", modalidad := .derecho,
    destinatario := "Todo sindicato, federación o confederación sindical, y toda asociación empresarial",
    texto := "Todo sindicato, federación o confederación sindical, y toda asociación empresarial que reúna el requisito de legitimación, tendrá derecho a formar parte de la comisión negociadora",
    supuesto := fun s => s.reuneRequisitoLegitimacion,
    conducta := fun s => s.formaParteComision }
]

def aplicaId (ns : Normas Caso) (id : String) (s : Caso) : Bool :=
  match ns.find? (fun n => n.id == id) with
  | some n => aplica ns n s
  | none => false

def veredictoAplica (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => aplicaId (normas L) id s

def veredictoConforme (s : Caso) : Veredicto :=
  veredicto fun L => conforme (normas L) s

def veredictoEfecto (id : String) (s : Caso) : Veredicto :=
  veredicto fun L => (efectos (normas L) s).contains id

/-! ## Casos de prueba -/

-- Apartado 1
example : veredictoAplica "1.n1" { convenioEmpresaOInferior := true, comiteExiste := true } = .robusto := by decide +kernel

example : veredictoEfecto "1.n2" { convenioEmpresaOInferior := true, seccionesAcuerdan := true, seccionesSumenMayoria := true } = .robusto := by decide +kernel

example : veredictoAplica "1.n3" { convenioGrupoEmpresas := true } = .robusto := by decide +kernel

example : veredictoAplica "1.n4" { convenioGrupoTrabajadores := true, seccionesDesignadasMayoritariamente := true } = .interpretativo := by decide +kernel

-- Apartado 2
example : veredictoAplica "2.n3" { convenioSectorial := true, pctMiembrosComites := 10 } = .robusto := by decide +kernel

example : veredictoAplica "2.n3" { convenioSectorial := true, pctMiembrosComites := 9 } = .contradictorio := by decide +kernel

example : veredictoAplica "2.n1" { convenioSectorial := true, organizacionesAfiliadas := true } = .interpretativo := by decide +kernel

example : veredictoAplica "2.n2" { convenioSectorial := true, convenioNoTrasciende := false } = .contradictorio := by decide +kernel

-- Apartado 3
example : veredictoAplica "3.n1" { convenioEmpresaOInferior := true } = .robusto := by decide +kernel

example : veredictoAplica "3.n3" { convenioSectorial := true, pctEmpresarios := 10, pctTrabajadores := 10 } = .robusto := by decide +kernel

example : veredictoAplica "3.n4" { convenioSectorial := true, pctTrabajadores := 15 } = .robusto := by decide +kernel

example : veredictoAplica "3.n5" { convenioSectorial := true, pctEstatal := 10 } = .interpretativo := by decide +kernel

example : veredictoAplica "3.n6" { convenioSectorial := true, pctAutonomico := 14 } = .contradictorio := by decide +kernel

-- Apartado 4
example : veredictoAplica "4.n1" { convenioEstatal := true, sindicatoCCAARepresentativo := true } = .robusto := by decide +kernel

example : veredictoAplica "4.n2" { convenioEstatal := true, asociacionesReuneDA6 := true } = .robusto := by decide +kernel

example : veredictoAplica "4.n1" { convenioEstatal := false } = .contradictorio := by decide +kernel

-- Apartado 5 (caso infractor: derecho a la comisión negociadora)
example : veredictoConforme { reuneRequisitoLegitimacion := true, formaParteComision := false } = .contradictorio := by decide +kernel

example : veredictoConforme { reuneRequisitoLegitimacion := true, formaParteComision := true } = .robusto := by decide +kernel

example : veredictoConforme { reuneRequisitoLegitimacion := false } = .robusto := by decide +kernel

end ET.A87
