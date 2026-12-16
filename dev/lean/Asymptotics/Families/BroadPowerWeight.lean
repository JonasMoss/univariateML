module

public import Asymptotics.Families.BroadInformation
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

/-! # Local weighted density bounds for the generalized error model

In the scale and shape neighborhood where the scale is below two and
the shape is above half its reference value, a fixed stretched exponential
bounds the unnormalized density beyond two. It absorbs any nonnegative
power in the squared weight by the Gamma integral.

## Deviations

The envelope is for the unnormalized density on the positive half-line.
Bounds on the normalizer, scores and Hessian are separate.
-/

public section

open Set Filter Topology Real MeasureTheory

namespace Asymptotics.ThinEdge

theorem power_weight_of_nonneg {v r : ℝ} (hv : 0 < v) (hr : 0 ≤ r) :
    ∃ B : ℝ → ℝ, IntegrableOn B (Ioi 0) ∧
      ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 < x →
        exp (-powPhi (q 1) (x / exp (q 0))) * (1 + x ^ r) ^ 2 ≤ B x := by
  let C := (Icc (0 : ℝ) 2).indicator (fun _ ↦ (1 + (2 : ℝ) ^ r) ^ 2)
  let b := ((2 : ℝ) ^ (v / 2))⁻¹
  have hb : 0 < b := by unfold b; positivity
  have hi : Integrable C volume :=
    (integrable_indicator_iff measurableSet_Icc).mpr continuous_const.integrableOn_Icc
  have ht := integrableOn_rpow_mul_exp_neg_mul_rpow (s := r + r) (by linarith)
    (half_pos hv) hb
  refine ⟨fun x ↦ C x + 4 * (x ^ (r + r) * exp (-b * x ^ (v / 2))),
    hi.integrableOn.add (ht.const_mul 4), ?_⟩
  have hs : ∀ᶠ q in 𝓝 (jointPoint v).truth, exp (q 0) < 2 := by
    have hc : Continuous (fun q : JointParam ↦ exp (q 0)) := by fun_prop
    exact hc.continuousAt.eventually (gt_mem_nhds (show exp (0 : ℝ) < 2 by norm_num))
  have hu : ∀ᶠ q in 𝓝 (jointPoint v).truth, v / 2 < q 1 :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousAt.eventually
      (lt_mem_nhds (half_lt_self hv))
  filter_upwards [hs, hu] with q hq hu' x hx
  dsimp only [powPhi]
  rcases le_or_gt x 2 with hx2 | hx2
  · refine le_trans ?_ (le_add_of_nonneg_right (by positivity))
    unfold C
    rw [indicator_of_mem (show x ∈ Icc (0 : ℝ) 2 from ⟨hx.le, hx2⟩)]
    refine (mul_le_of_le_one_left (sq_nonneg _) (exp_le_one_iff.mpr
      (neg_nonpos.mpr (by positivity)))).trans ?_
    gcongr
  · unfold C
    rw [indicator_of_notMem (show x ∉ Icc (0 : ℝ) 2 from fun h ↦ hx2.not_ge h.2), zero_add]
    have hbase : 1 ≤ x / 2 := by linarith
    have hd : b * x ^ (v / 2) ≤ (x / exp (q 0)) ^ (q 1) := by
      unfold b
      rw [← div_eq_inv_mul, ← div_rpow hx.le (by norm_num)]
      exact (rpow_le_rpow_of_exponent_le hbase hu'.le).trans
        (rpow_le_rpow (by positivity) (div_le_div_of_nonneg_left hx.le (exp_pos _) hq.le)
          ((half_pos hv).trans hu').le)
    have hw : (1 + x ^ r) ^ 2 ≤ 4 * x ^ (r + r) := by
      have hl : 1 ≤ x ^ r := one_le_rpow (by linarith) hr
      rw [rpow_add hx]
      nlinarith [mul_nonneg (sub_nonneg.mpr hl) (show 0 ≤ 3 * x ^ r + 1 by positivity)]
    rw [neg_mul, ← mul_assoc, mul_comm (exp _)]
    exact mul_le_mul hw (exp_le_exp.mpr (neg_le_neg hd)) (exp_pos _).le (by positivity)

theorem power_weight {v : ℝ} (hv : 0 < v) :
    ∃ B : ℝ → ℝ, IntegrableOn B (Ioi 0) ∧
      ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 < x →
        exp (-powPhi (q 1) (x / exp (q 0))) * (1 + x ^ (3 * v)) ^ 2 ≤ B x :=
  power_weight_of_nonneg hv (by positivity)

end Asymptotics.ThinEdge
end
