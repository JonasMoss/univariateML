module

public import Asymptotics.Families.HuberTailBase

set_option linter.style.header false

/-! # Normal drift for arbitrary diverging Huber cutoffs

The mean log gain divided by the tail energy tends to minus six.
The argument uses the second excess moment and bounds the cost of
taking logarithms by the squared normalizer increment.

## Deviations

The location and scale are fixed at standardized normal truth.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments LeftHuberNormalExperiment
local notation "N" => gaussianReal 0 1

private theorem shell_mass :
    Tendsto (fun a ↦ weight a * (Z a - 1 - ∫ z,bump a z ∂N)) atTop (𝓝 6) := by
  have hq := (product_limit 0 0).div_const 2
  simp only [product, cutoff, zero_div, add_zero, kernel, max_self, neg_zero, exp_zero,
    sub_self, abs_zero, mul_zero, ne_eq, OfNat.ofNat_ne_zero, not_false_eq_true, zero_pow,
    one_mul] at hq
  have h₂ : Tendsto (fun a ↦ weight a * ((∫ z,bump a z^2 ∂N)/2)) atTop (𝓝 6) := by
    simpa [sq,mul_div_assoc,show (12:ℝ)/2 = 6 by norm_num] using hq
  obtain ⟨C,hC,hR⟩ := exp_positive_remainder
  have hh := ((normal_moment_limit (d:=1) le_rfl (by norm_num : 0<3)).mul
    ((tendsto_inv_atTop_zero (𝕜:=ℝ)).pow 2)).const_mul (C*sqrt (2*π))
  simp only [zero_pow (by norm_num : 2≠0),mul_zero,one_mul] at hh
  have h₃ : Tendsto (fun a ↦ weight a * (C * (∫ z,bump a z^3 * exp (bump a z) ∂N)))
      atTop (𝓝 0) := by
    apply hh.congr'
    filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
    unfold weight
    field_simp
  have hs := h₂.add h₃
  rw [add_zero] at hs
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' h₂ hs ?_ ?_
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
    exact mul_le_mul_of_nonneg_left (sub_nonneg.mp (integral_exp_remainder ha hC hR).1)
      (by unfold weight; positivity)
  filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
  rw [← mul_add,add_comm]
  exact mul_le_mul_of_nonneg_left (sub_le_iff_le_add.mp (integral_exp_remainder ha hC hR).2)
    (by unfold weight; positivity)

private theorem shell_mass_sq :
    Tendsto (fun a ↦ weight a * (Z a - 1)^2) atTop (𝓝 0) := by
  have hm := normal_moment_limit (d:=0) zero_le_one (by norm_num : 0<1)
  simp only [zero_mul,exp_zero,mul_one,pow_one] at hm
  have hd := (shell_mass.mul ((tendsto_inv_atTop_zero (𝕜:=ℝ)).pow 2)).add
    (hm.const_mul (sqrt (2*π)))
  have ht := (tendsto_pow_atTop (by norm_num : 2 ≠ 0)).atTop_mul_const
    (by norm_num : (0:ℝ)<1/2)
  have hp := ((tendsto_exp_neg_atTop_nhds_zero.comp ht).mul
    (tendsto_inv_atTop_zero (𝕜:=ℝ))).div_const (sqrt (2*π))
  have h := (hd.pow 2).mul hp
  simp only [zero_div,mul_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
  have hπ : 0 < sqrt (2*π) := by positivity
  simp only [weight,Function.comp_apply,exp_neg]
  field_simp
  ring

private theorem log_lower {x : ℝ} (hx : 1 ≤ x) : x - 1 - log x ≤ (x-1)^2 := by
  have hp := zero_lt_one.trans_le hx
  have h := log_le_sub_one_of_pos (inv_pos.mpr hp)
  rw [log_inv] at h
  have he : x - 1 + (x⁻¹ - 1) = (x-1)^2 / x := by field_simp; ring
  linarith [div_le_self (sq_nonneg (x-1)) hx]

theorem shell_drift_limit :
    Tendsto (fun a ↦ weight a * ((∫ z,bump a z ∂N) - log (Z a))) atTop (𝓝 (-6)) := by
  have he : Tendsto (fun a ↦ weight a * (Z a - 1 - log (Z a))) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds shell_mass_sq ?_ ?_
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
      exact mul_nonneg (by unfold weight; positivity)
        (sub_nonneg.mpr (log_le_sub_one_of_pos (Z_pos ha)))
    filter_upwards [eventually_gt_atTop (0:ℝ)] with a ha
    have hi : Integrable (fun z ↦ exp (bump a z)) N :=
      Integrable.of_integral_ne_zero (Z_pos ha).ne'
    have hz := integral_mono (integrable_const (μ:=N) (1:ℝ)) hi
      (fun z ↦ one_le_exp_iff.mpr (by unfold bump; positivity))
    apply mul_le_mul_of_nonneg_left (log_lower _) (by unfold weight; positivity)
    simpa [Z] using hz
  have h := he.sub shell_mass
  rw [zero_sub] at h
  exact h.congr fun a ↦ by ring

theorem shell_drift :
    ∃ a₀ : ℝ, 0 < a₀ ∧ ∀ a ≥ a₀,
      (∫ z,bump a z ∂N) - log (∫ z,exp (bump a z) ∂N) ≤ -1 / weight a := by
  obtain ⟨a₀,h⟩ := eventually_atTop.mp ((eventually_gt_atTop (0:ℝ)).and
    (shell_drift_limit.eventually (gt_mem_nhds (by norm_num : (-6:ℝ) < -1))))
  refine ⟨a₀,(h a₀ le_rfl).1,?_⟩
  intro a ha
  obtain ⟨hp,hm⟩ := h a ha
  rw [le_div_iff₀ (show 0 < weight a by unfold weight; positivity),mul_comm]
  exact hm.le

end Asymptotics.HuberTail
end
