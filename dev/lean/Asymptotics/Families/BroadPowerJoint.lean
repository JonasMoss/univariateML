module

public import Asymptotics.Families.BroadPowerScale
public import Asymptotics.Families.BroadScore

set_option linter.style.header false

/-! # Joint scale and shape scores for the broad power loss

The power damps the logarithm at zero, while one extra power dominates
the logarithm above one. Evaluating an affine dependence at 1, 2 and 4
separates the two score coordinates for every positive shape.

## Deviations

The shape score is centered by integration under the true law. This
does not differentiate the normalizing constant or establish the mean
Hessian identity.
-/

@[expose] public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

variable {v : ℝ}

noncomputable def powShape (v x : ℝ) := -(x ^ v * log x)

theorem powShape_measurable (v : ℝ) : Measurable (powShape v) := by
  unfold powShape
  fun_prop

theorem powShape_continuous (v : ℝ) : ContinuousOn (powShape v) (Ioi 0) := by
  intro x hx
  change 0 < x at hx
  apply ContinuousAt.continuousWithinAt
  unfold powShape
  fun_prop (disch := first | exact Or.inl hx.ne' | exact hx.ne')

theorem powScore_continuous (v : ℝ) : ContinuousOn (fun x ↦ powScore v x 0) (Ioi 0) := by
  intro x hx
  change 0 < x at hx
  apply ContinuousAt.continuousWithinAt
  unfold powScore
  fun_prop (disch := first | exact Or.inl hx.ne' | exact hx.ne')

theorem powShape_memLp (hv : 0 < v) :
    MemLp (powShape v) 2 (halfLaw (power (powerScale v) v) (powerScale v)) := by
  let μ := halfLaw (power (powerScale v) v) (powerScale v)
  have : IsProbabilityMeasure μ := power_probability hv
  have hi := power_moment_integrable hv (k := v + v + (v + v)) (by linarith)
  have hm := powShape_measurable v
  have hp : ∀ᵐ x ∂μ, 0 < x :=
    (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  apply (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr
  have hdom : Integrable (fun x : ℝ ↦ (1 / v) ^ 2 + x ^ (v + v + (v + v)) / v ^ 2) μ :=
    (integrable_const _).add (hi.div_const _)
  apply hdom.mono' (hm.pow_const 2).aestronglyMeasurable
  filter_upwards [hp] with x hx
  rw [Real.norm_eq_abs, abs_of_nonneg (sq_nonneg _), powShape, neg_sq]
  rcases le_total x 1 with h | h
  · have hb := abs_log_mul_self_rpow_lt x v hx h hv
    rw [mul_comm (log x)] at hb
    apply le_trans _ (le_add_of_nonneg_right (by positivity))
    exact sq_le_sq.mpr (hb.le.trans (le_abs_self _))
  · have hb := mul_le_mul_of_nonneg_left (log_le_rpow_div hx.le hv)
      (rpow_pos_of_pos hx v).le
    apply le_trans _ (le_add_of_nonneg_left (sq_nonneg _))
    rw [rpow_add hx, rpow_add hx, ← sq, ← div_pow, mul_div_assoc]
    exact pow_le_pow_left₀ (mul_nonneg (by positivity) (log_nonneg h)) hb 2

theorem powScore_affine_rank (hv : 0 < v) (a b d : ℝ)
    (h : ∀ x : ℝ, 0 < x → a * powScore v x 0 + b * powShape v x = d) :
    a = 0 ∧ b = 0 := by
  have h₁ := h 1 one_pos
  have h₂ := h 2 (by norm_num)
  have h₄ := h (2 * 2) (by norm_num)
  simp only [powScore, powShape, mul_zero, exp_zero, mul_one, one_rpow, log_one,
    neg_zero, add_zero] at h₁ h₂ h₄
  rw [mul_rpow (by norm_num : (0 : ℝ) ≤ 2) (by norm_num : (0 : ℝ) ≤ 2),
    log_mul (by norm_num) (by norm_num)] at h₄
  have hz : 0 < (2 : ℝ) ^ v - 1 := sub_pos.mpr (one_lt_rpow (by norm_num) hv)
  have he : a * (v * ((2 : ℝ) ^ v - 1) ^ 2) = 0 := by
    linear_combination 2 * (2 : ℝ) ^ v * h₂ - h₄ - (2 * (2 : ℝ) ^ v - 1) * h₁
  have ha := (mul_eq_zero.mp he).resolve_right (by positivity)
  have hb : b * ((2 : ℝ) ^ v * log 2) = 0 := by
    rw [ha] at h₁ h₂
    linear_combination h₁ - h₂
  exact ⟨ha, (mul_eq_zero.mp hb).resolve_right
    (mul_pos (by positivity) (log_pos (by norm_num))).ne'⟩

theorem power_joint_moments (hv : 0 < v) :
    let μ := halfLaw (power (powerScale v) v) (powerScale v)
    let F := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    ScoreMoments μ F (scoreCovariance μ F) :=
  (power_family hv).joint_moments hv (power_score_moments hv)
    (powShape_measurable v) (powShape_memLp hv) (powScore_continuous v)
    (powShape_continuous v) (powScore_affine_rank hv)

end Asymptotics.ThinEdge

end
