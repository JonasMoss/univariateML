import UnivariateML.Family.Certificate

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

private def grid : Parser ℚ := do
  let s ← token
  guard (s.utf8ByteSize ≤ 41)
  let some x := s.toInt? | failure
  guard (x.natAbs < 10 ^ 40 && toString x == s)
  return (x : ℚ) / 10 ^ 26

private def box : Parser Box := do
  let lo ← grid
  let hi ← grid
  guard (lo ≤ hi)
  return ⟨lo, hi⟩

private def boxes (n : ℕ) : Parser (Fin n → Box) := do
  let v ← Vector.ofFnM (n := n) fun _ ↦ box
  return v.get

private def probe (n : ℕ) : Parser (Probe n) := do
  let k ← grid
  guard (0 < k)
  return ⟨k, ← boxes n, ← box, ← box⟩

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

private def check {n : ℕ} (family : String) (xs : Fin n → ℕ) : Parser Bool := do
  match family with
  | "normal" =>
    let out ← outcome
    guard (← get).isEmpty
    return normal xs out
  | "weibull" =>
    guard ((← token) == "ok")
    let shape ← outputWord
    let scale ← outputWord
    guard ((← token) == "1")
    let z ← boxes n
    let a ← probe n
    let b ← probe n
    guard (← get).isEmpty
    return weibull xs shape scale z a b
  | _ => failure

private def verify (request certificate : String) : Option Bool := do
  let "U1" :: family :: count :: data := request.splitOn " " | none
  let n ← word count
  guard (1 ≤ n && n ≤ 64 && n == data.length)
  let xs := (← data.mapM word).toArray
  let suffix ← certificate.dropPrefix? (request ++ " ")
  let (ok, _) ← (check (n := xs.size) family fun i ↦ xs[i]).run (suffix.copy.splitOn " ")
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
