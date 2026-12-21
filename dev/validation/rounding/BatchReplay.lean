import UnivariateML.Family.LaplaceFit
import UnivariateML.Family.DiscreteLaplaceFit
import UnivariateML.Family.NegBinomialFit
import UnivariateML.Family.NormalHeldFit
import UnivariateML.Family.HalfNormalFit
import UnivariateML.Family.PositiveFit
import UnivariateML.Family.CountFit

open UnivariateML

private def scalar : Generic.ScalarFit.Result → String
  | .invalid => "invalid"
  | .multiple => "multiple"
  | .unbounded => "unbounded"
  | .overflow => "overflow"
  | .certified w ok => s!"{w} {if ok then 1 else 0}"

private def discrete : DiscreteLaplace.WordFit.Result → String
  | .invalid => "invalid"
  | .unattained => "unattained"
  | .overflow => "overflow"
  | .certified w ok => s!"{w} {if ok then 1 else 0}"

private def pair : Normal.WordFit.Outcome → String
  | .invalid => "invalid"
  | .unbounded => "unbounded"
  | .overflow => "overflow"
  | .certified m s ok => s!"{m} {s} {if ok then 1 else 0}"

private def realFit (id hold : ℕ) (xs : Array ℕ) : Option String :=
  let d : Fin xs.size → ℕ := fun i ↦ xs[i]
  match id with
  | 1 => some (scalar (Normal.HeldFit.fitMean d hold))
  | 2 => some (scalar (Normal.HeldFit.fitSd d hold))
  | 3 => some (pair (HalfNormal.WordFit.fit d))
  | 4 => some (scalar (HalfNormal.WordFit.heldSpread d hold))
  | 5 => some (scalar (HalfNormal.WordFit.heldCenter d hold))
  | 6 => some (scalar (PositiveFit.exponential d))
  | 7 => some (scalar (PositiveFit.rayleigh d))
  | 8 => some (scalar (Laplace.WordFit.fit d hold))
  | _ => none

private def replay (parts : List String) : Option String := do
  let tag :: held :: samples := parts | none
  let id ← tag.toNat?
  if id < 9 then
    realFit id (← held.toNat?) (← samples.mapM String.toNat?).toArray
  else
    let m ← held.toInt?
    let xs := (← samples.mapM String.toInt?).toArray
    let x : Fin xs.size → ℤ := fun i ↦ xs[i]
    match id with
    | 9 => return scalar (CountFit.fit .poisson x)
    | 10 => return scalar (CountFit.fit .geometric x)
    | 11 => return scalar (CountFit.fit (.binomial m) x)
    | 12 => return scalar (NegBinomial.WordFit.fit x (← held.toNat?))
    | 13 => return discrete (DiscreteLaplace.WordFit.fit x m)
    | _ => none

/-- Read the native driver identifier, hold and samples as decimal integers.
Real fields are unsigned binary64 words, count fields are signed integers. -/
def main : IO Unit := do
  let input ← IO.getStdin
  repeat
    let line ← input.getLine
    if line.isEmpty then break
    let some out := replay (line.trimAscii.toString.splitOn " ")
      | throw (IO.userError s!"Malformed fit request: {line}")
    IO.println out
