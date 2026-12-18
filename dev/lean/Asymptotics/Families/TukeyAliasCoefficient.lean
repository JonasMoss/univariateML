module

public import Asymptotics.Families.TukeyAliasEnvelope
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Threshold.Uniform
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.Calculus.FDeriv.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Continuous quadratic coefficients at the uniform Tukey law

## Deviations

The coefficient is extended by zero off the open unit interval.
Its value at shape one is the second Taylor coefficient in shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {u s : ℝ}

abbrev strip := Icc (1 / 2 : ℝ) 1

theorem strip_pos (hs : s ∈ strip) : 0 < s := by linarith [hs.1]

theorem unit_ae : ∀ᵐ u ∂uniformLaw 0 1, u ∈ Ioo (0 : ℝ) 1 := by
  rw [show uniformLaw 0 1 = volume.restrict (Ioo (0 : ℝ) 1) by simp [uniformLaw]]
  exact ae_restrict_mem measurableSet_Ioo

theorem strip_left : ∀ᶠ s in 𝓝[<] (1 : ℝ), s ∈ strip ∧ s < 1 := by
  filter_upwards [self_mem_nhdsWithin,
    eventually_nhdsWithin_of_eventually_nhds (lt_mem_nhds (by norm_num : (1 : ℝ)/2 < 1))]
    with s h1 hp
  exact ⟨⟨le_of_lt hp, le_of_lt h1⟩, h1⟩

def coeff (s : ℝ) := (Ioo (0 : ℝ) 1).indicator fun u ↦ dslope (dslope (gain u) 1) 1 s

theorem coeff_cont (hs : 0 < s) (u : ℝ) : ContinuousAt (fun t ↦ coeff t u) s := by
  by_cases hu : u ∈ Ioo (0 : ℝ) 1
  · simp only [coeff, indicator_of_mem hu]
    exact (((gain_analytic hu hs).dslope 1).dslope 1).continuousAt
  · simp only [coeff, indicator_of_notMem hu]
    exact continuousAt_const

theorem gain_exact (hu : u ∈ Ioo (0 : ℝ) 1) (s : ℝ) :
    gain u s = (1-s) * score u + (1-s)^2 * coeff s u := by
  have h := sub_smul_dslope (gain u) 1 s
  have h' := sub_smul_dslope (dslope (gain u) 1) 1 s
  rw [smul_eq_mul, gain_zero] at h
  rw [smul_eq_mul, dslope_same, (gain_deriv hu).deriv] at h'
  rw [coeff, indicator_of_mem hu]
  linear_combination -h - (s-1) * h'

theorem coeff_bound (hu : u ∈ Ioo (0 : ℝ) 1) (hs : s ∈ strip) :
    |coeff s u| ≤ 8 * weight u ^ 2 := by
  have aux (t : ℝ) (ht : t ∈ strip) (h : t < 1) :
      |coeff t u| ≤ 8 * weight u ^ 2 := by
    have hh := (gain_bounds hu ht).2
    rw [gain_exact hu, add_sub_cancel_left, abs_mul, abs_of_nonneg (sq_nonneg _)] at hh
    exact (mul_le_mul_iff_right₀ (sq_pos_of_pos (sub_pos.mpr h))).mp hh
  rcases hs.2.eq_or_lt with h|h
  · subst s
    exact le_of_tendsto (((coeff_cont one_pos u).abs).continuousWithinAt
      (s := Iio (1 : ℝ)) |>.tendsto) (strip_left.mono fun t ht ↦ aux t ht.1 ht.2)
  exact aux _ hs h

private def approxCoeff (s : ℝ) := (Ioo (0 : ℝ) 1).indicator fun u ↦
  (log (density (2*u) (subuniformParam s)) + log 2 - (1-s)*score u) / (1-s)^2

private theorem approx_meas (hs : s ∈ strip) : Measurable (approxCoeff s) := by
  have hm := fitted_density_measurable
    (show subuniformParam s ∈ wideDomain from ⟨strip_pos hs, hs.2⟩)
  exact (((((Real.measurable_log.comp (hm.comp (measurable_const.mul measurable_id))).add_const
    (log 2)).sub (measurable_const.mul score_measurable)).div_const _).indicator measurableSet_Ioo)

private theorem approx_eq (hs : s ∈ strip) (h1 : s < 1) : coeff s = approxCoeff s := by
  funext u
  by_cases hu : u ∈ Ioo (0 : ℝ) 1
  · rw [approxCoeff, indicator_of_mem hu, ← gain_eq hu hs, gain_exact hu, add_sub_cancel_left,
      mul_div_cancel_left₀ _ (sq_pos_of_pos (sub_pos.mpr h1)).ne']
  · simp [coeff, approxCoeff, hu]

theorem coeff_meas (hs : s ∈ strip) : Measurable (coeff s) := by
  classical
  rcases hs.2.eq_or_lt with h|h
  · subst s
    let f := fun t ↦ if t ∈ strip then approxCoeff t else fun _ ↦ 0
    apply measurable_of_tendsto_metrizable' (f := f) (𝓝[<] (1 : ℝ))
    · intro t
      unfold f
      split
      · exact approx_meas ‹_›
      · exact measurable_const
    apply Tendsto.congr' (f₁ := coeff)
    · filter_upwards [strip_left] with t ht
      simp only [f, ht.1, ite_true, approx_eq ht.1 ht.2]
    exact tendsto_pi_nhds.mpr fun u ↦ (coeff_cont one_pos u).continuousWithinAt.tendsto
  rw [approx_eq hs h]
  exact approx_meas hs

theorem coeff_int (hs : s ∈ strip) : Integrable (coeff s) (uniformLaw 0 1) := by
  apply (weight_integrable.const_mul 8).mono' (coeff_meas hs).aestronglyMeasurable
  filter_upwards [unit_ae] with u hu
  rw [Real.norm_eq_abs]
  exact coeff_bound hu hs

end Asymptotics.TukeyLambdaRegular.Alias
end
end
