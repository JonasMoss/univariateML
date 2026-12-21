module

public import UnivariateML.Family.NormalRange
public import UnivariateML.Generic.Binary64Search
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Outcomes of joint normal fitting on binary64 words

## Deviations
Words and sample sizes are naturals. Sizes outside the native range and
inputs outside the finite word range are invalid. The generic search step
here requires exact comparisons. NormalFit supplies them from the data.
-/

@[expose] public section

namespace UnivariateML.Normal.WordFit

open Generic.Binary64

variable {n : ℕ}

inductive Outcome where
  | invalid
  | unbounded
  | overflow
  | certified (location scale : ℕ) (inDomain : Bool)
  deriving Repr, DecidableEq

def ValidInput (d : Fin n → ℕ) : Prop :=
  0 < n ∧ n < 2 ^ 64 ∧ ∀ i, finite (d i)

instance (d : Fin n → ℕ) : Decidable (ValidInput d) := by
  unfold ValidInput finite
  infer_instance

/-- The full outcome contract. Overflow is impossible for a joint normal fit. -/
def Correct (d : Fin n → ℕ) (r : Outcome) : Prop :=
  let x := decode ∘ d
  let ll := fun p : ℝ × ℝ ↦ logLik x p.1 p.2
  match r with
  | .invalid => ¬ ValidInput d
  | .unbounded => ValidInput d ∧ (∀ i j, x i = x j) ∧ ¬ BddAbove (ll '' domain)
  | .overflow => False
  | .certified m s ok =>
    ValidInput d ∧ (∃ i j, x i ≠ x j) ∧
    (∀ p, p ∈ domain ∧ IsMaxOn ll domain p ↔ p = (mean x, sd x (mean x))) ∧
    rounds (mean x) m ∧ rounds (sd x (mean x)) s ∧ (ok = true ↔ 0 < decode s)

def solve (mc sc : ℕ → Ordering) (neg : Bool) : Outcome :=
  match Search.result mc neg, Search.result sc false with
  | some m, some s => .certified m s (decide (s ≠ 0))
  | _, _ => .overflow

theorem solve_correct {d : Fin n → ℕ} (hd : ValidInput d)
    (hx : ∃ i j, decode (d i) ≠ decode (d j))
    {mc sc : ℕ → Ordering} {neg : Bool}
    (hm : Search.ExactCmp mc (mean (decode ∘ d)))
    (hs : Search.ExactCmp sc (sd (decode ∘ d) (mean (decode ∘ d))))
    (hn : neg = true ↔ mean (decode ∘ d) < 0) :
    Correct d (solve mc sc neg) := by
  obtain ⟨mBound, sBound⟩ := range_bounds hd.1 d hd.2.2
  have nonneg : 0 ≤ sd (decode ∘ d) (mean (decode ∘ d)) := Real.sqrt_nonneg _
  unfold solve
  cases h₁ : Search.result mc neg with
  | none => exact (mBound.not_ge ((Search.overflow_iff hm neg).mp h₁)).elim
  | some m =>
    cases h₂ : Search.result sc false with
    | none => exact (sBound.not_ge ((Search.overflow_iff hs false).mp h₂)).elim
    | some s =>
      have rs := Search.result_rounds hs (iff_of_false Bool.false_ne_true nonneg.not_gt) h₂
      exact ⟨hd, hx, jointMLE hd.1 hx, Search.result_rounds hm hn h₁, rs,
        decide_eq_true_iff.trans (positive_iff nonneg rs)⟩

end UnivariateML.Normal.WordFit
