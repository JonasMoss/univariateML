module

public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # GB2 penalties near a one-sided exponential law

The two widths encode the reciprocal power and the opposite tail scale.
Bernoulli's inequality controls the penalty uniformly on the negative
half-line, including the gamma and double Pareto axes.

## Deviations

The positive-width formula has a total extension at the origin. Its value
there is zero. The hard trial requires a
separate support condition.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Edge
noncomputable section

def penalty (u k z : ℝ) :=
  if 0 < u then
    if 0 < k then (u/k) * log (1 + exp (-z/u) / (1 + u/k))
    else exp (-z/u)
  else max (-z) 0 / k

variable {u k z : ℝ}

theorem penalty_nonneg (hu : 0 ≤ u) (hk : 0 ≤ k) (z : ℝ) : 0 ≤ penalty u k z := by
  unfold penalty
  split_ifs
  · exact mul_nonneg (div_nonneg hu hk) (log_nonneg (le_add_of_nonneg_right (by positivity)))
  · exact (exp_pos _).le
  · exact div_nonneg (le_max_right _ _) hk

theorem penalty_anti (hu : 0 ≤ u) (hk : 0 ≤ k) : Antitone (penalty u k) := by
  intro x y hxy
  have h := exp_le_exp.mpr (div_le_div_of_nonneg_right (neg_le_neg hxy) hu)
  unfold penalty
  split_ifs
  · exact mul_le_mul_of_nonneg_left (log_le_log (by positivity)
      (add_le_add_right (div_le_div_of_nonneg_right h (by positivity)) _)) (by positivity)
  · exact h
  · exact div_le_div_of_nonneg_right (max_le_max (neg_le_neg hxy) le_rfl) hk

theorem penalty_scale (u k z : ℝ) {w : ℝ} (hw : 0 < w) :
    penalty (w*u) (w*k) (w*z) = penalty u k z := by
  have he (x : ℝ) : 0 < w*x ↔ 0 < x := mul_pos_iff_of_pos_left hw
  unfold penalty
  simp only [he, ← mul_neg, mul_div_mul_left _ _ hw.ne']
  rw [show max (w * -z) 0 = w * max (-z) 0 by rw [mul_max_of_nonneg _ _ hw.le, mul_zero],
    mul_div_mul_left _ _ hw.ne']

theorem penalty_upper (hu : 0 ≤ u) (hk : 0 ≤ k) (hz : 0 ≤ z) :
    penalty u k z ≤ exp (-z/u) := by
  unfold penalty
  split_ifs
  · have h := log_le_sub_one_of_pos (show 0 < 1 + exp (-z/u) / (1 + u/k) by positivity)
    rw [add_sub_cancel_left] at h
    apply (mul_le_mul_of_nonneg_left h (div_nonneg hu hk)).trans
    rw [← mul_div_assoc, div_le_iff₀ (by positivity : 0 < 1 + u/k)]
    nlinarith [exp_pos (-z/u)]
  · exact le_rfl
  · rw [max_eq_right (neg_nonpos.mpr hz), zero_div]
    exact (exp_pos _).le

private theorem bernoulli {p : ℝ} (hp : 1 ≤ p) (t : ℝ) :
    t ≤ p * log (1 + exp t / p) := by
  have hp0 : 0 < p := zero_lt_one.trans_le hp
  have h := one_add_mul_self_le_rpow_one_add
    (show -1 ≤ exp t / p by linarith [div_pos (exp_pos t) hp0]) hp
  rw [mul_div_cancel₀ _ hp0.ne'] at h
  have h' := log_le_log (exp_pos t) ((le_add_of_nonneg_left zero_le_one).trans h)
  rwa [log_exp, log_rpow (by positivity)] at h'

theorem penalty_lower (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : 0 < u + k) (z : ℝ) :
    -z ≤ (u + k) * penalty u k z := by
  rcases hu.eq_or_lt with h|hu
  · subst u
    rw [zero_add] at hw
    simp only [penalty, lt_self_iff_false, ite_false, zero_add, mul_div_cancel₀ _ hw.ne']
    exact le_max_left _ _
  rcases hk.eq_or_lt with h|hk
  · subst k
    rw [penalty, ite_eq_left hu, ite_eq_right (lt_irrefl _), add_zero, ← div_le_iff₀' hu]
    linarith [add_one_le_exp (-z/u)]
  · rw [penalty, ite_eq_left hu, ite_eq_left hk, ← mul_assoc,
      show (u + k)*(u/k) = u*(1+u/k) by field_simp; ring, mul_assoc, ← div_le_iff₀' hu]
    exact bernoulli (le_add_of_nonneg_right (by positivity)) _

theorem penalty_deriv (hu : 0 < u) (hk : 0 ≤ k) (z : ℝ) :
    HasDerivAt (penalty u k) (-(k+(u + k)*exp (z/u))⁻¹) z := by
  have h := (((hasDerivAt_id' z).neg).div_const u).exp
  rcases hk.eq_or_lt with h0|hk
  · subst k
    convert h using 1
    · ext x; simp [penalty, hu]
    simp only [Pi.neg_apply, add_zero, zero_add, neg_div, exp_neg]
    field_simp
  · have hc := ((h.div_const (1+u/k)).const_add 1).log (by dsimp; positivity)
    convert hc.const_mul (u/k) using 1
    · ext x; simp [penalty, hu, hk]
    simp only [Pi.neg_apply, neg_div, exp_neg]
    field_simp
    ring

end
end Asymptotics.GB2Edge
end
