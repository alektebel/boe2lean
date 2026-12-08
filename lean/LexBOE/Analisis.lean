import LexBOE.Basico
/-!
# Búsqueda de anomalías sobre casos muestreados

Dado un artículo (`normas : L → Normas σ`), una lista de casos y una lista de lecturas, cuenta por
norma y por pareja de normas, y devuelve líneas de texto con los hallazgos candidatos:

* `CONFLICTO p q` — permiso `p` y prohibición `q` aplican a la vez y, en toda la muestra, todo lo
  que `p` permite lo prohíbe `q` (al menos `minConflicto` veces): el permiso queda vacío.
* `DILEMA n m` — dos deberes que coinciden al menos `minDilema` veces y nunca se cumplen a la vez,
  aunque por sus frecuencias por separado se esperarían ≥ `minDilema`/2 cumplimientos conjuntos:
  cumplir uno parece obligar a infringir el otro.
* `REPARADORA m n` — cuando ambas aplican, `n` está siempre incumplida: `m` es la consecuencia de
  incumplir `n` (contrary-to-duty). Estructura normal, se informa aparte.
* `ANULADA n` — el supuesto de `n` se da, pero siempre la desplaza una excepción.
* `INALCANZABLE n` — su supuesto no se da en ningún caso de la muestra.

Las normas cuya conducta es constante en la muestra (p. ej. `fun _ => true`) no entran en
parejas: harían conflicto o dilema con todo.

Son candidatos: el muestreo no es exhaustivo y los casos aleatorios pueden combinar hechos
imposibles en la realidad. Cada uno se revisa a mano o se fija con un `example` y `decide`.
-/

namespace LexBOE
variable {σ L : Type}

def esDeber (n : Norma σ) : Bool :=
  n.modalidad == .obligacion || n.modalidad == .derecho || n.modalidad == .prohibicion

def esDeber' (n : Norma σ) : Bool := esDeber n

/-- ¿Cumple `s` el deber `n` (supuesta su aplicación)? -/
def cumpleDeber (n : Norma σ) (s : σ) : Bool :=
  match n.modalidad with
  | .prohibicion => !n.conducta s
  | _ => n.conducta s

def analizar (normas : L → Normas σ) (lecturas : List L) (casos : List σ)
    (minDilema : Nat := 12) (minConflicto : Nat := 5) : List String := Id.run do
  let k := match lecturas.head? with
    | some l => (normas l).length
    | none => 0
  let mut sup := Array.replicate k 0
  let mut apl := Array.replicate k 0
  let mut juntas := Array.replicate (k * k) 0     -- dos deberes aplican a la vez
  let mut ambos := Array.replicate (k * k) 0      -- …y ambos se cumplen
  let mut soloI := Array.replicate (k * k) 0      -- …y sólo se cumple el primero
  let mut soloJ := Array.replicate (k * k) 0      -- …y sólo se cumple el segundo
  let mut permitidas := Array.replicate (k * k) 0  -- p aplica, q aplica, se hace lo que p permite
  let mut prohibidas := Array.replicate (k * k) 0  -- …y q lo prohíbe
  let mut testigo : Array (Option Nat) := Array.replicate (k * k) none
  let mut condV := Array.replicate k 0   -- veces que la conducta es verdadera (aplicando la norma)
  let mut condF := Array.replicate k 0   -- …y falsa
  let mut nl := 0   -- lecturas analizadas: cada caso cuenta una vez por lectura
  for l in lecturas do
    let ns := normas l
    if ns.length != k then continue
    nl := nl + 1
    let arr := ns.toArray
    for (s, ci) in casos.zipIdx do
      let ap := arr.map fun n => aplica ns n s
      for i in [0:k] do
        if arr[i]!.supuesto s then sup := sup.modify i (· + 1)
        if ap[i]! then
          apl := apl.modify i (· + 1)
          if arr[i]!.conducta s then condV := condV.modify i (· + 1) else condF := condF.modify i (· + 1)
      for i in [0:k] do
        if !ap[i]! then continue
        let n := arr[i]!
        for j in [0:k] do
          if j ≤ i || !ap[j]! then continue
          let m := arr[j]!
          if esDeber n && esDeber m then
            juntas := juntas.modify (i * k + j) (· + 1)
            match cumpleDeber n s, cumpleDeber m s with
            | true, true => ambos := ambos.modify (i * k + j) (· + 1)
            | true, false => soloI := soloI.modify (i * k + j) (· + 1)
            | false, true => soloJ := soloJ.modify (i * k + j) (· + 1)
            | false, false => pure ()
          -- permiso/prohibición, en ambos órdenes
          for (a, b) in [(i, j), (j, i)] do
            let p := arr[a]!
            let q := arr[b]!
            if p.modalidad == .permiso && q.modalidad == .prohibicion && p.conducta s
                && !p.excepcionDe.contains q.id && !q.excepcionDe.contains p.id then
              permitidas := permitidas.modify (a * k + b) (· + 1)
              if q.conducta s then
                prohibidas := prohibidas.modify (a * k + b) (· + 1)
                if testigo[a * k + b]! == none then testigo := testigo.set! (a * k + b) (some ci)
  let ns := match lecturas.head? with
    | some l => (normas l).toArray
    | none => #[]
  -- Una conducta constante en la muestra no distingue nada: sus parejas no se informan.
  let varia (i : Nat) : Bool := condV[i]! > 0 && condF[i]! > 0
  let mut out : List String := []
  for i in [0:k] do
    for j in [0:k] do
      if !(varia i && varia j) then continue
      let t := permitidas[i * k + j]!
      -- si la conducta prohibida fuera independiente, se esperarían t·P(¬q) casos permitidos y no
      -- prohibidos; exigir que esa cifra sea ≥ minConflicto descarta coberturas por azar
      let tq := condV[j]! + condF[j]!
      if t ≥ minConflicto * nl && prohibidas[i * k + j]! == t
          && t * condF[j]! ≥ minConflicto * tq * nl then
        out := out ++ [s!"CONFLICTO {ns[i]!.id} {ns[j]!.id} juntas={t} caso={(testigo[i * k + j]!).getD 0}"]
  for i in [0:k] do
    if sup[i]! == 0 then out := out ++ [s!"INALCANZABLE {ns[i]!.id}"]
    else if apl[i]! == 0 then out := out ++ [s!"ANULADA {ns[i]!.id} supuesto={sup[i]!}"]
    for j in [i+1:k] do
      if !(varia i && varia j) then continue
      let t := juntas[i * k + j]!
      -- cumplimientos conjuntos esperados si fueran independientes: t·pᵢ·pⱼ ≥ minDilema/2
      let ti := condV[i]! + condF[i]!
      let tj := condV[j]! + condF[j]!
      let pi := if esDeber' ns[i]! then (if ns[i]!.modalidad == .prohibicion then condF[i]! else condV[i]!) else 0
      let pj := if esDeber' ns[j]! then (if ns[j]!.modalidad == .prohibicion then condF[j]! else condV[j]!) else 0
      let esperado2 := 2 * t * pi * pj   -- comparar con minDilema · ti · tj
      if t ≥ minDilema * nl && ambos[i * k + j]! == 0 && esperado2 ≥ minDilema * ti * tj * nl then
        let si := soloI[i * k + j]!
        let sj := soloJ[i * k + j]!
        -- Si cuando ambas aplican una siempre está incumplida, la otra es una norma reparadora
        -- (contrary-to-duty: «si no hay preaviso, podrá rechazar»), no un dilema.
        if si > 0 && sj > 0 then
          out := out ++ [s!"DILEMA {ns[i]!.id} {ns[j]!.id} juntas={t}"]
        else if si == 0 then
          out := out ++ [s!"REPARADORA {ns[j]!.id} {ns[i]!.id} juntas={t}"]
        else
          out := out ++ [s!"REPARADORA {ns[i]!.id} {ns[j]!.id} juntas={t}"]
  return out

/-- Submuestra de a lo sumo `n` elementos, salteada: con un paso fijo (`i % paso = 0`) las
lecturas elegidas fijaban siempre los últimos bits a la vez; un salto impar las mezcla. -/
def submuestra (xs : List α) (n : Nat) : List α :=
  if xs.length ≤ n then xs else
  (List.range n).filterMap fun i => xs[(i * 37 + 11) % xs.length]?

end LexBOE

namespace LexBOE
variable {σ L : Type}

/-- Resultado jurídico de un caso: normas infringidas y efectos producidos. -/
def resultado (ns : Normas σ) (s : σ) : List String × List String := (infracciones ns s, efectos ns s)

/-- Sensibilidad de cada término abierto. `lecturas` debe ser la enumeración completa, en el orden
estándar (`[true, false].flatMap …`: el primer campo es el bit más significativo y `true` = 0).
Para cada bit `j` cuenta los casos en que cambiar sólo ese bit, dejando fijos los demás, cambia el
resultado en alguna lectura: cuántas veces ese término decide el caso. -/
def sensibilidad (normas : L → Normas σ) (lecturas : List L) (nbits : Nat) (casos : List σ) :
    List Nat := Id.run do
  let ls := lecturas.toArray
  let mut cuenta := Array.replicate nbits 0
  for s in casos do
    let res := ls.map fun l => resultado (normas l) s
    for j in [0:nbits] do
      let mascara := 2 ^ (nbits - 1 - j)
      let decide := (List.range res.size).any fun i =>
        let i' := i ^^^ mascara
        i' < res.size && res[i]! != res[i']!
      if decide then cuenta := cuenta.modify j (· + 1)
  return cuenta.toList

end LexBOE
