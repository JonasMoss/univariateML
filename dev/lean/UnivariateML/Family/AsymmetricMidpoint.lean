module

public import UnivariateML.Family.AsymmetricLogisticBracket
import UnivariateML.Family.AsymmetricGap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strict scale bounds for unequal shapes

At a location zero the positive corrections to the upper response limit
sum to n A. If one log excess lies at or below the fitted location then
its correction alone is at least (A + B) / 2. This excludes equality
even when the exact excess is a rounding midpoint.

## Deviations
The two directions use sufficient conditions 2 n A < B or 2 n B < A.
It does not require a spread score or a nonconstant sample.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Midpoint

open Real LocationScale.Score

variable {n : ℕ} {A B : ℚ}

theorem below {x : Fin n → ℝ} {s k : ℝ} (pivot : Fin n)
    (ha : 0 < A) (hb : 0 < B) (hsmall : 2 * n * A < B)
    (hk : 0 < k) (hc : loc (psi A B) x s k = 0) : s < x pivot := by
  have pa : 0 < (A : ℝ) := Rat.cast_pos.mpr ha
  have pb : 0 < (B : ℝ) := Rat.cast_pos.mpr hb
  have small : 2 * (n : ℝ) * A < B := by exact_mod_cast hsmall
  let r (i : Fin n) := psi A B (k * (x i - s))
  have pos (i : Fin n) (_ : i ∈ Finset.univ) : 0 ≤ (A : ℝ) - r i := by
    simp only [r, psi, sub_sub_cancel]
    positivity
  have bound := Finset.single_le_sum pos (Finset.mem_univ pivot)
  change ∑ i, r i = 0 at hc
  rw [Finset.sum_sub_distrib, hc, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul] at bound
  by_contra! h
  have le : r pivot ≤ psi A B 0 := (psi_strict pa pb).monotone
    (mul_nonpos_of_nonneg_of_nonpos hk.le (sub_nonpos.mpr h))
  rw [psi, exp_zero] at le
  linarith

theorem below_scale {y : Fin n → ℝ} {s k : ℝ} (pivot : Fin n)
    (ha : 0 < A) (hb : 0 < B) (hsmall : 2 * n * A < B)
    (hk : 0 < k) (hs : 0 < s) (hp : 0 < y pivot)
    (hc : loc (psi A B) (fun i ↦ log (y i)) (log s) k = 0) : s < y pivot :=
  (log_lt_log_iff hs hp).mp (below pivot ha hb hsmall hk hc)

/-- Swap the shapes and negate log excesses to reverse the strict bound. -/
theorem above_scale {y : Fin n → ℝ} {s k : ℝ} (pivot : Fin n)
    (ha : 0 < A) (hb : 0 < B) (hsmall : 2 * n * B < A)
    (hk : 0 < k) (hs : 0 < s) (hp : 0 < y pivot)
    (hc : loc (psi A B) (fun i ↦ log (y i)) (log s) k = 0) : y pivot < s := by
  have reflected : loc (psi B A) (fun i ↦ -log (y i)) (-log s) k = 0 := by
    have flip (v : ℝ) : k * (-v - -log s) = -(k * (v - log s)) := by ring
    simpa only [loc, flip, Gap.reflect, Finset.sum_neg_distrib, neg_eq_zero] using hc
  exact (log_lt_log_iff hp hs).mp (neg_lt_neg_iff.mp (below pivot hb ha hsmall hk reflected))

end UnivariateML.AsymmetricLogistic.Midpoint
