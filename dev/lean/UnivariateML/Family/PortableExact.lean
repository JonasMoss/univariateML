module

public import UnivariateML.Family.NormalHeldFit
public import UnivariateML.Family.HalfNormalFit
public import UnivariateML.Family.PositiveFit
public import UnivariateML.Family.CountFit
public import UnivariateML.Family.NegBinomialFit
public import UnivariateML.Family.LaplaceFit
public import UnivariateML.Family.DiscreteLaplaceFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Replay of exact U1 fits

The dispatcher recomputes the suffix from the independently supplied data.
A family with a held parameter names its free coordinate where necessary.
Signed integer fields are transmitted as unsigned two's-complement words.

## Deviations
The caller checks word widths and sample framing. The theorem below concerns
integer decoding. The family modules prove the typed outcomes separately.
String parsing, dispatch, rendering and the native producer are outside those proofs.
-/

@[expose] public section

namespace UnivariateML.PortableExact

/-- Interpret an unsigned two's-complement word as an integer. -/
def signedWord (w : ℕ) : ℤ :=
  if w < 2 ^ 63 then (w : ℤ) else (w : ℤ) - 2 ^ 64

/-- Select the unique signed 64-bit representative with the specified low bits. -/
theorem signedWord_correct {w : ℕ} (hw : w < 2 ^ 64) (z : ℤ) :
    z = signedWord w ↔ DiscreteLaplace.WordFit.int64 z ∧ z % 2 ^ 64 = (w : ℤ) := by
  unfold signedWord DiscreteLaplace.WordFit.int64
  split <;> norm_num at * <;> omega

def flag (b : Bool) : String := if b then "1" else "0"

def scalar : Generic.ScalarFit.Result → String
  | .invalid => "invalid"
  | .unbounded => "unbounded"
  | .multiple => "multiple"
  | .overflow => "overflow"
  | .certified w b => s!"ok {w} {flag b}"

def joint : Normal.WordFit.Outcome → String
  | .invalid => "invalid"
  | .unbounded => "unbounded"
  | .overflow => "overflow"
  | .certified w v b => s!"ok {w} {v} {flag b}"

def discrete : DiscreteLaplace.WordFit.Result → String
  | .invalid => "invalid"
  | .unattained => "unattained"
  | .overflow => "overflow"
  | .certified w b => s!"ok {w} {flag b}"

/-- Recompute the U1 response for exact families other than joint normal,
which has a dedicated typed checker. Reject unknown family and hold combinations. -/
def run {n : ℕ} (family : String) (xs : Fin n → ℕ) (fixed : Option ℕ) : Option String :=
  let counts := signedWord ∘ xs
  match family, fixed with
  | "halfnormal", none => some (joint (HalfNormal.WordFit.fit xs))
  | "normal_mean", some s => some (scalar (Normal.HeldFit.fitMean xs s))
  | "normal_sd", some c => some (scalar (Normal.HeldFit.fitSd xs c))
  | "halfnormal_center", some s => some (scalar (HalfNormal.WordFit.heldSpread xs s))
  | "halfnormal_spread", some c => some (scalar (HalfNormal.WordFit.heldCenter xs c))
  | "laplace", some c => some (scalar (Laplace.WordFit.fit xs c))
  | "exponential", none => some (scalar (PositiveFit.exponential xs))
  | "rayleigh", none => some (scalar (PositiveFit.rayleigh xs))
  | "poisson", none => some (scalar (CountFit.fit .poisson counts))
  | "geometric", none => some (scalar (CountFit.fit .geometric counts))
  | "binomial", some m => some (scalar (CountFit.fit (.binomial (signedWord m)) counts))
  | "negbinomial", some s => some (scalar (NegBinomial.WordFit.fit counts s))
  | "discrete_laplace", some c =>
    some (discrete (DiscreteLaplace.WordFit.fit counts (signedWord c)))
  | _, _ => none

end UnivariateML.PortableExact
