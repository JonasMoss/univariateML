module

public import UnivariateML.Family.AsymmetricLogisticBracket
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strict scale bound for small upper shapes

At a location zero the positive corrections to the upper response limit
sum to n A. If one log excess lies at or below the fitted location then
its correction alone is at least (A + B) / 2. This excludes equality
even when the exact excess is a rounding midpoint.

## Deviations
This one-sided bound uses the sufficient condition 2 n A < B.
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

end UnivariateML.AsymmetricLogistic.Midpoint
