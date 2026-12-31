module
public import UnivariateML.Family.SichelIndex
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Algebraic constraints on limits of Sichel count probabilities

The cells k! P(X = k) are moments of an exponentially tilted measure.
They are log-convex. Integrating the recurrence one index lower also
supplies the inequality at k = 0.

## Deviations

The constraints are necessary. No converse moment problem is asserted.
-/

namespace UnivariateML.Sichel
open MixedPoisson

theorem cell_pos {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 < cell p k :=
  mul_pos (by positivity) (mass_pos hp k)

theorem cell_le {p : Parameter} (hp : p ∈ domain) (k : ℕ) : cell p k ≤ (k.factorial:ℝ) := by
  let _ := mix_probability hp
  exact mul_le_of_le_one_right (by positivity)
    (MixedPoisson.mass_le_one measurable_id (mix_ae_pos p) k)

theorem cell_logConvex {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    cell p (k+1) ^ 2 ≤ cell p k * cell p (k+2) := by
  let a := cell p k
  let b := cell p (k+1)
  have h : 0 ≤ ∫ w, (b^2 * term p k w + a^2 * term p (k+2) w) -
      (2*a*b) * term p (k+1) w ∂base := by
    apply integral_nonneg_of_ae
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
    convert mul_nonneg (show 0 ≤ term p k w by
      unfold term
      have hw' : 0 < w := hw
      exact (mul_pos (mul_pos (weight_pos p w) (Real.exp_pos _)) (pow_pos hw' _)).le)
      (sq_nonneg (a*w-b)) using 1
    unfold term
    ring
  have hs : Integrable (fun w ↦ b^2 * term p k w + a^2 * term p (k+2) w) base :=
    ((term_integrable hp k).const_mul _).add ((term_integrable hp (k+2)).const_mul _)
  rw [integral_sub hs ((term_integrable hp (k+1)).const_mul _),
    integral_add ((term_integrable hp k).const_mul _) ((term_integrable hp (k+2)).const_mul _),
    integral_const_mul, integral_const_mul, integral_const_mul,
    term_integral hp, term_integral hp, term_integral hp] at h
  apply le_of_mul_le_mul_left _ (mul_pos (Z_pos hp) (cell_pos hp k))
  dsimp [a,b] at h
  linarith

theorem cell_first {p : Parameter} (hp : p ∈ domain) :
    2*p.index*cell p 0 ≤ (p.psi+2)*cell p 1 := by
  let q : Parameter := { p with index := p.index-1 }
  have hq : q ∈ domain := hp
  have he (k : ℕ) : Z q * cell q (k+1) = Z p * cell p k := by
    rw [← term_integral hq, ← term_integral hp]
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
    have hh : weight q w * w = weight p w := by
      conv_lhs => rhs; rw [← Real.exp_log (show 0 < w from hw)]
      rw [weight, weight, ← Real.exp_add]
      congr 1
      dsimp [q]
      ring
    unfold term
    rw [← hh]
    ring
  have h := recurrence hq 0
  have hc := mul_pos hq.1 (cell_pos hq 0)
  change 0 < p.chi * cell q 0 at hc
  change p.chi * cell q 0 + 2 * (p.index - 1) * cell q 1 - p.psi * cell q 2 =
    2 * cell q 2 - 2 * ((0:ℕ) + 1 : ℝ) * cell q 1 at h
  have hl : 2*p.index*cell q 1 ≤ (p.psi+2)*cell q 2 := by norm_num at h; linarith
  apply le_of_mul_le_mul_left _ (Z_pos hp)
  linarith [mul_le_mul_of_nonneg_left hl (Z_pos hq).le,
    congrArg (fun z ↦ 2*p.index*z) (he 0), congrArg (fun z ↦ (p.psi+2)*z) (he 1)]

end UnivariateML.Sichel
end
