module

public import UnivariateML.Family.GumbelCheck
public import UnivariateML.Family.LogisticCheck

set_option linter.style.header false

/-!
# Real-line witnesses in units of the proposed spread's binade

Only the witness changes units. Recheck every sign, symmetry and cut using
the original data and proposed words. Even an incorrect normalization by
the producer cannot supply evidence about a different sample.

## Deviations
The scaled format requires a positive normal spread. These are soundness
results on acceptance. They make no completeness or native execution claim.
-/

@[expose] public section

namespace UnivariateML.ScaledCheck

open Set Generic.Binary64 Generic.RationalExp Weibull.Check

variable {n : ℕ}

/-- Drop the significand fraction. Guard positivity before using the result. -/
def unit (v : ℕ) : ℚ := rational (v / 2^52 * 2^52)

def expand (s : ℚ) (b : Box) : Box := ⟨b.lo * s, b.hi * s⟩

def restore (s : ℚ) (p : Probe n) : Probe n :=
  { p with k := p.k / s, cutLog := expand s p.cutLog, shift := p.shift * s }

def gumbel (xs : Fin n → ℕ) (a b : Probe n) (w v : ℕ) : Bool :=
  let s := unit v
  decide (0 < s) && Gumbel.Check.check 6 34 xs (restore s a) (restore s b) w v

theorem gumbel_correct {xs : Fin n → ℕ} {a b : Probe n} {w v : ℕ}
    (h : gumbel xs a b w v = true) :
    (∀ i, finite (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ Gumbel.domain ∧ IsMaxOn
      (fun q ↦ Gumbel.logLik (decode ∘ xs) q.1 q.2) Gumbel.domain p) ∧
      rounds p.1 w ∧ rounds p.2 v :=
  Gumbel.Check.check_correct (Bool.and_eq_true_iff.mp h).2

def logistic (xs : Fin n → ℕ) (w : Logistic.Check.Witness n)
    (pair : Option (Fin n → Fin n)) (mu sigma : ℕ) : Bool :=
  let s := unit sigma
  decide (0 < s) && Logistic.Check.check 6 34 xs
    { w with c := expand s w.c, k := expand s⁻¹ w.k } pair mu sigma

theorem logistic_correct {xs : Fin n → ℕ} {w : Logistic.Check.Witness n}
    {pair : Option (Fin n → Fin n)} {mu sigma : ℕ}
    (h : logistic xs w pair mu sigma = true) :
    (∀ i, finite (xs i)) ∧
    ∃! p : ℝ × ℝ, (p ∈ LocationScale.domain ∧ IsMaxOn
      (LocationScale.logLik LocScaleInstances.logisticLoss (decode ∘ xs)) LocationScale.domain p) ∧
      rounds p.1 mu ∧ rounds p.2 sigma :=
  Logistic.Check.check_correct (Bool.and_eq_true_iff.mp h).2

end UnivariateML.ScaledCheck
