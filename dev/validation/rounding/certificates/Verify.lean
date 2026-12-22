import UnivariateML.Family.AsymmetricScaledPair
import UnivariateML.Family.AsymmetricHuge
import UnivariateML.Family.AsymmetricBalanced
import UnivariateML.Family.AsymmetricTailProfile
import UnivariateML.Family.HuberCheck
import UnivariateML.Family.GompertzScaledCheck
import UnivariateML.Family.AsymmetricLevels
import UnivariateML.Family.AsymmetricPairOverflow
import UnivariateML.Family.CauchyDiskCheck
import UnivariateML.Family.PortableRational
import UnivariateML.Family.ScaledCheck
import UnivariateML.Family.PortableExact
import UnivariateML.Family.GumbelCheck
import UnivariateML.Family.FrechetCheck
import UnivariateML.Family.LogLogisticCheck
import UnivariateML.Family.Certificate
import UnivariateML.Family.HeldCheck

/-!
Standalone U1 verifier. Each independently supplied request is followed by
its certificate. The wire format and this decoder are outside the theorems
about the typed checkers. Input is only ever read as data.
-/

namespace Wire

open UnivariateML.Certificate
open UnivariateML.Generic.RationalExp (Box)
open UnivariateML.Weibull.Check (Probe)

private def word (s : String) : Option ℕ := do
  guard (s.utf8ByteSize ≤ 20)
  let x ← s.toNat?
  guard (x < 2 ^ 64 && toString x == s)
  return x

private abbrev Parser := StateT (List String) Option

private def token : Parser String := do
  let t :: ts ← get | failure
  set ts
  return t

private def grid (digits places : ℕ) : Parser ℚ := do
  let s ← token
  guard (s.utf8ByteSize ≤ digits + 1)
  let some x := s.toInt? | failure
  guard (x.natAbs < 10 ^ digits && toString x == s)
  return (x : ℚ) / 10 ^ places

private def readBox (endpoint : Parser ℚ) : Parser Box := do
  let lo ← endpoint
  let hi ← endpoint
  guard (lo ≤ hi)
  return ⟨lo, hi⟩

private def box := readBox (grid 40 26)

private def boxes (n : ℕ) (read : Parser Box := box) : Parser (Fin n → Box) := do
  let v ← Vector.ofFnM (n := n) fun _ ↦ read
  return v.get

private def probe (n : ℕ) (unit : Parser ℚ) : Parser (Probe n) := do
  let shift ← if (← get).head? == some "shift" then do
    let _ ← token
    let s ← unit
    guard (s != 0)
    pure s
  else pure 0
  let k ← unit
  guard (0 < k)
  let read := readBox unit
  return ⟨k, ← boxes n read, ← read, ← read, shift⟩

private def settings (scalar : Bool) : Parser (ℕ × ℕ × Parser ℚ) := do
  match (← get).head? with
  | some "fine" =>
    let _ ← token
    return (6, 40, grid 62 42)
  | some "finewide" =>
    guard scalar
    let _ ← token
    return (16, 44, grid 62 42)
  | some "wide" =>
    let _ ← token
    return (16, 34, grid 40 26)
  | _ => return (6, 34, grid 40 26)

private def outputWord : Parser ℕ := do
  let some x := word (← token) | failure
  return x

private def outcome : Parser UnivariateML.Normal.WordFit.Outcome := do
  match ← token with
  | "invalid" => return .invalid
  | "unbounded" => return .unbounded
  | "overflow" => return .overflow
  | "ok" =>
    let m ← outputWord
    let s ← outputWord
    let f ← token
    guard (f == "0" || f == "1")
    return .certified m s (f == "1")
  | _ => failure

open UnivariateML
open UnivariateML.Generic.Binary64 (stop)
open UnivariateML.Weibull.Check (rational)

private def rectangle (n : ℕ) (read : Parser Box := box) :
    Parser (Logistic.Check.Witness n × Option (Fin n → Fin n)) := do
  let bit ← token
  guard (bit == "0" || bit == "1")
  let c ← readBox (grid 80 60)
  let k ← readBox (grid 80 60)
  let w := Logistic.Check.Witness.mk c k (← boxes n read) (← boxes n read)
    (← boxes n read) (← boxes n read)
  return (w, if bit == "1" then some Fin.rev else none)

private def check {n : ℕ} (family : String) (xs : Fin n → ℕ)
    (fixed : Option ℕ) : Parser Bool := do
  guard (fixed.isSome == (family == "frechet"))
  if family == "normal" then
    let out ← outcome
    guard (← get).isEmpty
    return normal xs out
  guard ((← token) == "ok")
  let u ← outputWord
  let v ← outputWord
  guard ((← token) == "1" && 0 < v && v < stop)
  if family != "gumbel" && family != "logistic" then
    guard (0 < u && u < stop)
  if (← get).head? == some "scaled" then
    let _ ← token
    if family == "gumbel" then
      let a ← probe n (grid 40 26)
      let b ← probe n (grid 40 26)
      return ScaledCheck.gumbel xs a b u v
    guard (family == "logistic")
    let (w, pair) ← rectangle n
    return ScaledCheck.logistic xs w pair u v
  let (m, d, unit) ←
    if family == "logistic" then pure (6, 34, grid 40 26)
    else settings (family != "loglogistic")
  let read := readBox unit
  match family with
  | "weibull" =>
    let z ← boxes n read
    let a ← probe n unit
    let b ← probe n unit
    return Weibull.Check.check m d xs z a b u v
  | "frechet" =>
    let some mu := fixed | failure
    let z ← boxes n read
    let a ← probe n unit
    let b ← probe n unit
    return Frechet.Check.check m d xs mu z a b u v
  | "gumbel" =>
    let a ← probe n unit
    let b ← probe n unit
    return Gumbel.Check.check m d xs a b u v
  | "logistic" =>
    let (w, pair) ← rectangle n read
    return Logistic.Check.check m d xs w pair u v
  | "loglogistic" =>
    let z ← boxes n read
    let l ← read
    let h ← read
    let (w, pair) ← rectangle n read
    if hn : 0 < n then
      let i : Fin n := ⟨0, hn⟩
      let q := rational (xs i) * rational (xs i.rev)
      return LogLogistic.Check.check m d xs z w l h (pair.map fun r ↦ (r, q)) u v
    else failure
  | _ => failure

/-- The boolean says whether the free word is the center on the model axis. -/
private def heldFamily : String → Option (Held.Family × Bool)
  | "weibull_scale" => some (.weibull, true)
  | "weibull_shape" => some (.weibull, false)
  | "frechet_scale" => some (.frechet, true)
  | "frechet_shape" => some (.frechet, false)
  | "gumbel_location" => some (.gumbel, true)
  | "gumbel_scale" => some (.gumbel, false)
  | "logistic_location" => some (.logistic, true)
  | "logistic_scale" => some (.logistic, false)
  | "loglogistic_scale" => some (.loglogistic, true)
  | "loglogistic_shape" => some (.loglogistic, false)
  | _ => none

private def checkHeld {n : ℕ} (f : Held.Family) (center : Bool) (xs : Fin n → ℕ)
    (fixed mu : ℕ) : Parser Bool := do
  guard ((← token) == "ok")
  let v ← outputWord
  guard ((← token) == "1")
  if f.logged || !center then guard (0 < v && v < stop)
  match ← token with
  | "reflect" =>
    guard (f == .logistic && center)
    return Held.reflection xs fixed Fin.rev v
  | "cuts" =>
    -- For real-axis families, Held.axisBox constructs exact point boxes
    -- from the original words. The log witnesses are unused.
    let dummy : Box := ⟨0, 0⟩
    let z ← if f.logged then boxes n else pure (fun _ ↦ dummy)
    let lower ← if f.logged then box else pure dummy
    let upper ← if f.logged then box else pure dummy
    let w : Held.Witness n := ⟨z, lower, upper, ← boxes n, ← boxes n⟩
    return Held.check 6 34 f center xs fixed mu w v
  | _ => failure

private def binaryExponent : Parser ℤ := do
  let s ← token
  guard (s.utf8ByteSize ≤ 5)
  let some e := s.toInt? | failure
  guard (-1074 ≤ e && e ≤ 1023 && toString e == s)
  return e

private def disk {n : ℕ} (xs : Fin n → ℕ) : Parser Bool := do
  guard ((← token) == "ok")
  let a ← outputWord
  let b ← outputWord
  guard (Generic.Binary64.mag a < stop && 0 < b && b < stop)
  guard ((← token) == "1")
  let mode ← token
  guard (mode == "disk" || mode == "disk2")
  let e ← if mode == "disk2" then binaryExponent else pure 0
  let factor := (2 : ℚ) ^ e
  let m ← grid 80 50
  let s ← grid 80 50
  let r ← grid 80 50
  let u ← grid 80 50
  let v ← grid 80 50
  guard (← get).isEmpty
  return decide (Cauchy.Disk.Check.Accept xs (m*factor) (s*factor) r u v a b)

private def model (family : String) (holds : List ℕ) :
    Option AsymmetricLogistic.Public.Model := do
  guard (holds.all PortableRational.ok)
  match family, holds with
  | "gb2", [a, b] => return .gb2 (rational a) (rational b)
  | "fpareto", [a, b, t] => return .fpareto (rational a) (rational b) (rational t)
  | "burr", [a] => return .burr (rational a)
  | "pareto4", [a, t] => return .pareto4 (rational a) (rational t)
  | "invburr", [a] => return .invburr (rational a)
  | _, _ => none

private def profileFit {n : ℕ} (xs : Fin n → ℕ) (f : AsymmetricLogistic.Public.Model)
    (a : ℕ) (status : String) (b : ℕ := 0) : Parser Bool := do
  let e ← if status == "ok" then binaryExponent else pure 0
  let read := readBox (grid 70 48)
  let z ← boxes n read
  let c ← read
  let k ← read
  let bottom ← read
  let top ← read
  let powers := boxes n (readBox (grid 76 48))
  let l := AsymmetricLogistic.Profile.Probe.mk bottom (← powers) (← powers)
  let r := AsymmetricLogistic.Profile.Probe.mk top (← powers) (← powers)
  let result : AsymmetricLogistic.Pair.Levels.Scale ←
    if status == "ok" then do pure (.word (← read) e b)
    else pure (.limit (status == "scaleoverflow"))
  guard (← get).isEmpty
  return decide (AsymmetricLogistic.Profile.Accept f xs z c k l r a result)

private def tailPowers (n : ℕ) : Parser (Fin n → AsymmetricLogistic.Tail.Witness) := do
  let v ← Vector.ofFnM (n := n) fun _ ↦ do
    let s ← token
    guard (s.utf8ByteSize ≤ 5)
    let some e := s.toInt? | failure
    guard (e.natAbs ≤ 4097 && toString e == s)
    return AsymmetricLogistic.Tail.Witness.mk e (← readBox (grid 45 40))
  return v.get

private def tailFit {n : ℕ} (xs : Fin n → ℕ) (f : AsymmetricLogistic.Public.Model)
    (a : ℕ) (status : String) (b : ℕ := 0) (pivotScale : Bool := false)
    (reflect : Bool := false) : Parser Bool := do
  let e ← if status == "ok" && !pivotScale && !reflect then binaryExponent else pure 0
  let index ← outputWord
  let pivot ← if h : index < n then pure (⟨index, h⟩ : Fin n) else failure
  let z ← boxes n (readBox (grid 80 60))
  let mirror ← if reflect then do
    let v ← Vector.ofFnM (n := n) fun _ ↦ do
      let j ← outputWord
      if h : j < n then pure (⟨j, h⟩ : Fin n) else failure
    pure (some v.get)
  else pure none
  let c ← readBox (grid 70 48)
  let k ← readBox (grid 370 48)
  let bottom ← readBox (grid 380 350)
  let top ← readBox (grid 380 350)
  let l := AsymmetricLogistic.TailProfile.Probe.mk bottom (← tailPowers n) (← tailPowers n)
  let r := AsymmetricLogistic.TailProfile.Probe.mk top (← tailPowers n) (← tailPowers n)
  let result : AsymmetricLogistic.Pair.Levels.Scale ←
    if pivotScale || reflect then pure (.word (Logistic.Check.pointBox 0) 0 b)
    else if status == "ok" then do pure (.word (← readBox (grid 45 40)) e b)
    else pure (.limit (status == "scaleoverflow"))
  guard (← get).isEmpty
  return decide (AsymmetricLogistic.TailProfile.Accept f xs pivot z c k l r a result pivotScale mirror)

private def asymmetric {n : ℕ} (xs : Fin n → ℕ) (f : AsymmetricLogistic.Public.Model) :
    Parser Bool := do
  let status ← token
  if status == "scaleoverflow" || status == "scalezero" then
    let a ← outputWord
    guard (0 < a && a < stop)
    let mode ← token
    if mode == "hugeboundary" then
      let z ← boxes n (readBox (grid 80 60))
      let c ← readBox (grid 80 60)
      let k ← readBox (grid 240 200)
      let d ← readBox (grid 80 60)
      guard (← get).isEmpty
      return decide (AsymmetricLogistic.Huge.Accept f xs z c k d a (.limit (status == "scaleoverflow")))
    if mode == "tailboundary" then return ← tailFit xs f a status
    if mode == "profileboundary" then return ← profileFit xs f a status
    if mode == "levelsboundary" then
      guard (n > 2)
      let x ← outputWord
      let y ← outputWord
      let h ← readBox (grid 520 200)
      let t ← readBox (grid 45 40)
      let l ← readBox (grid 80 60)
      let r ← readBox (grid 80 60)
      guard (← get).isEmpty
      return decide (AsymmetricLogistic.Pair.Levels.Accept f xs x y h t l r a
        (.limit (status == "scaleoverflow")))
    guard (mode == "asymboundary")
    if hn : n = 2 then
      let ys : Fin 2 → ℕ := fun i ↦ xs (Fin.cast hn.symm i)
      let h ← readBox (grid 520 200)
      let t ← readBox (grid 45 40)
      let l ← readBox (grid 80 60)
      let r ← readBox (grid 80 60)
      guard (← get).isEmpty
      return decide (AsymmetricLogistic.Pair.Extreme f ys h t l r a (status == "scaleoverflow"))
    else failure
  guard (status == "ok")
  let a ← outputWord
  let b ← outputWord
  guard (0 < a && a < stop && 0 < b && b < stop)
  guard ((← token) == "1")
  let mode ← token
  if mode == "asymlevels" then
    guard (n > 2)
    let x ← outputWord
    let y ← outputWord
    let e ← binaryExponent
    let h ← readBox (grid 520 200)
    let t ← readBox (grid 45 40)
    let s ← readBox (grid 45 40)
    let l ← readBox (grid 80 60)
    let r ← readBox (grid 80 60)
    guard (← get).isEmpty
    return decide (AsymmetricLogistic.Pair.Levels.Accept f xs x y h t l r a (.word s e b))
  if mode == "asympair" || mode == "asymgeneral" || mode == "asymtie" || mode == "asymscaled" then
    if hn : n = 2 then
      let ys : Fin 2 → ℕ := fun i ↦ xs (Fin.cast hn.symm i)
      if mode == "asymscaled" then
        let h ← readBox (grid 520 200)
        guard (← get).isEmpty
        return decide (AsymmetricLogistic.Pair.Scaled f ys h a b)
      if mode == "asymtie" then
        let h ← readBox (grid 520 200)
        let t ← readBox (grid 45 40)
        let l ← readBox (grid 80 60)
        let r ← readBox (grid 80 60)
        guard (← get).isEmpty
        return decide (AsymmetricLogistic.Pair.Tie f ys h t l r a b)
      let e ← binaryExponent
      let h ← readBox (grid 520 200)
      let t ← readBox (grid 45 40)
      let s ← readBox (grid 45 40)
      if mode == "asymgeneral" then
        let l ← readBox (grid 80 60)
        let r ← readBox (grid 80 60)
        guard (← get).isEmpty
        return decide (AsymmetricLogistic.Pair.General f ys h t s l r e a b)
      guard (← get).isEmpty
      return decide (AsymmetricLogistic.Pair.Accept f ys h t s e a b)
    else failure
  if mode == "asymbalanced" || mode == "asymshift" then
    let e ← binaryExponent
    let z ← boxes n (readBox (grid 80 60))
    let c ← readBox (grid 80 60)
    let k ← readBox (grid 240 200)
    if mode == "asymshift" then
      let d ← readBox (grid 80 60)
      let s ← readBox (grid 45 40)
      guard (← get).isEmpty
      return decide (AsymmetricLogistic.Huge.Accept f xs z c k d a (.word s e b))
    let s ← readBox (grid 45 40)
    guard (← get).isEmpty
    return decide (AsymmetricLogistic.Balanced.Accept f xs z c k s e a b)
  if mode == "asymreflect" then return ← tailFit xs f a status b false true
  if mode == "asympivot" then return ← tailFit xs f a status b true
  if mode == "asymtail" then return ← tailFit xs f a status b
  if mode == "asymprofile" then return ← profileFit xs f a status b
  let wide := mode == "asym2" || mode == "asym2fine"
  guard (mode == "asym" || mode == "asymfine" || wide)
  let e ← if wide then binaryExponent else pure 0
  let fine := mode == "asymfine" || mode == "asym2fine"
  let read := readBox (if fine then grid 70 48 else grid 50 30)
  let z ← boxes n read
  let c ← read
  let k ← read
  let w := Logistic.Check.Witness.mk c k (← boxes n read) (← boxes n read)
    (← boxes n read) (← boxes n read)
  let s ← read
  guard (← get).isEmpty
  if wide then
    return decide (AsymmetricLogistic.Public.WideAccept (if fine then 48 else 32) f xs z w s e a b)
  let (m, d) := if fine then (64, 48) else (16, 32)
  return decide (AsymmetricLogistic.Public.Accept m d f xs z w s a b)

private def huber {n : ℕ} (xs : Fin n → ℕ) (cutoff : ℕ) : Parser Bool := do
  match ← token with
  | "multiple" => return decide (Huber.Check.Multiple xs cutoff)
  | "unbounded" => return decide (Huber.Check.Unbounded xs cutoff)
  | "ok" =>
    let u ← outputWord
    let v ← outputWord
    guard (Generic.Binary64.mag u < stop && v < stop)
    guard ((← token) == (if v == 0 then "0" else "1"))
    guard ((← token) == "core")
    let tags ← Vector.ofFnM (n := n) fun _ ↦ outputWord
    return decide (Huber.Check.Accept xs cutoff tags.get u v)
  | _ => failure

private def gompertz {n : ℕ} (xs : Fin n → ℕ) : Parser Bool := do
  guard ((List.ofFn xs).all PortableRational.ok)
  let x := rational ∘ xs
  match ← token with
  | "invalid" => return decide (Gompertz.ScaledCheck.Invalid x)
  | "unbounded" => return decide (Gompertz.ScaledCheck.Unbounded x)
  | "unattained" => return decide (Gompertz.ScaledCheck.Unattained x)
  | "ok" =>
    let a ← outputWord
    let b ← outputWord
    guard (a < stop && b < stop)
    guard ((← token) == (if a == 0 || b == 0 then "0" else "1"))
    guard ((← token) == "growth")
    let m ← grid 33 0
    guard (2^107 ≤ m ∧ m < 2^108)
    let s ← token
    guard (s.utf8ByteSize ≤ 5)
    let some k := s.toInt? | failure
    guard (-1280 ≤ k && k ≤ 1024 && toString k == s)
    let scale := (2 : ℚ) ^ k
    let M := (List.ofFn x).foldl max 0
    return decide (Gompertz.ScaledCheck.Accept x M ((m-1)*scale) ((m+2)*scale) a b)
  | _ => failure

private def verify (request certificate : String) : Option Bool := do
  let "U1" :: family :: count :: data := request.splitOn " " | none
  let n ← word count
  guard (1 ≤ n && n ≤ 64 && n ≤ data.length && data.length ≤ n + 3)
  let words ← data.mapM word
  let xs := (words.take n).toArray
  let sample := fun i : Fin xs.size ↦ xs[i]
  let suffix ← certificate.dropPrefix? (request ++ " ")
  if family == "huber" then
    guard (data.length == n + 1)
    let some cutoff := words[n]? | none
    let (ok, []) ← (huber sample cutoff).run (suffix.copy.splitOn " ") | none
    return ok
  if family == "gompertz" then
    guard (data.length == n)
    let (ok, []) ← (gompertz sample).run (suffix.copy.splitOn " ") | none
    return ok
  if family == "cauchy" then
    guard (data.length == n)
    if suffix.copy == "unbounded" then return decide (Cauchy.Disk.Check.Majority sample)
    if suffix.copy == "multiple" then return decide (Cauchy.Disk.Check.Balanced sample)
    if suffix.copy == "unattained" then return decide (Cauchy.Disk.Check.Split sample)
    let (ok, []) ← (disk sample).run (suffix.copy.splitOn " ") | none
    return ok
  if let some f := model family (words.drop n) then
    if suffix.copy == "poweroverflow" then
      return decide (AsymmetricLogistic.Pair.Overflow f sample)
    if suffix.copy == "unbounded" then
      return decide (AsymmetricLogistic.Public.Constant f sample)
    if suffix.copy == "invalid" then
      return decide (AsymmetricLogistic.Public.InvalidExcess f sample)
    let (ok, []) ← (asymmetric sample f).run (suffix.copy.splitOn " ") | none
    return ok
  guard (data.length ≤ n + 2)
  if let some (f, center) := heldFamily family then
    let fixed ← words[n]?
    let mu := words[n + 1]?
    guard (mu.isSome == (f == .frechet))
    let parser := checkHeld f center sample fixed (mu.getD 0)
    let (ok, []) ← parser.run (suffix.copy.splitOn " ") | none
    return ok
  if suffix.copy == "defer" then return false
  if let some expected := PortableRational.run family sample (words.drop n) then
    return suffix.copy == expected
  guard (data.length ≤ n + 1)
  let fixed := words[n]?
  if let some expected := PortableExact.run family sample fixed then
    return suffix.copy == expected
  let (ok, []) ← (check family sample fixed).run (suffix.copy.splitOn " ") | none
  return ok

/-- Keep one extra byte to mark an overlong line. An invalid request still
consumes the next line, so it cannot shift the pairing of later records. -/
def run (input output : IO.FS.Stream) : IO Unit := do
  let mut line := ByteArray.empty
  let mut pending : Option String := none
  repeat
    let chunk ← input.read 4096
    if chunk.isEmpty then break
    for b in chunk do
      if b == 10 then
        let s := if line.size ≤ 65536 then (String.fromUTF8? line).getD "" else ""
        line := ByteArray.empty
        match pending with
        | none => pending := some s
        | some request =>
          let ok := (verify request s).getD false
          output.putStrLn (if ok then "accept" else "reject")
          pending := none
      else if line.size ≤ 65536 then
        line := line.push b
  if pending.isSome || !line.isEmpty then output.putStrLn "reject"

end Wire

def main : IO Unit := do
  Wire.run (← IO.getStdin) (← IO.getStdout)
