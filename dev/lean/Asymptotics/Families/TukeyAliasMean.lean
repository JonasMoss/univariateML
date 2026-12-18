module

public import Asymptotics.Families.TukeyAliasCoefficient
import Asymptotics.Families.TukeyShapeInformation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Threshold.Uniform
import Mathlib.Analysis.Calculus.FDeriv.Analytic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The one-sided information identity from normalization

## Deviations

The identity is for the second Taylor coefficient of the log density
at shape one with both endpoints held fixed. Dominated convergence is
applied to density differences approaching the boundary from below.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {u s : ℝ}

private def exp2 := dslope (dslope Real.exp 0) 0

private theorem exp2_zero : exp2 0 = 1 / 2 := by
  have hf : HasFPowerSeriesAt Real.exp (NormedSpace.expSeries ℝ ℝ) 0 := by
    rw [Real.exp_eq_exp_ℝ]
    exact NormedSpace.hasFPowerSeriesAt_exp_zero_of_radius_pos (by
      rw [NormedSpace.expSeries_radius_eq_top]; simp)
  rw [exp2, dslope_same, hf.dslope_fslope.deriv]
  change (NormedSpace.expSeries ℝ ℝ).fslope.coeff 1 = _
  rw [FormalMultilinearSeries.coeff_fslope]
  change (NormedSpace.expSeries ℝ ℝ 2 fun _ ↦ 1) = _
  rw [NormedSpace.expSeries_apply_eq_div]
  norm_num

private theorem exp2_eq (x : ℝ) : exp x - 1 - x = x^2 * exp2 x := by
  have h := sub_smul_dslope Real.exp 0 x
  have h' := sub_smul_dslope (dslope Real.exp 0) 0 x
  simp only [sub_zero, smul_eq_mul, exp_zero, dslope_same, Real.deriv_exp] at h h'
  unfold exp2
  linear_combination -h - x * h'

private theorem exp_error {x : ℝ} (hx : exp x ≤ 2) :
    |exp x - 1 - x| ≤ 2*x^2 := by
  have hl := Real.add_one_le_exp x
  have ht := mul_le_mul_of_nonneg_right (Real.add_one_le_exp (-x)) (exp_pos x).le
  rw [← exp_add, neg_add_cancel, exp_zero] at ht
  rw [abs_of_nonneg (by linarith : 0 ≤ exp x - 1 - x)]
  rcases le_total x 0 with h|h
  · linarith [mul_le_mul_of_nonpos_left hl h]
  · linarith [mul_le_mul_of_nonneg_left ht h, mul_le_mul_of_nonneg_left hx (sq_nonneg x)]

private def rel (s u : ℝ) := 2 * density (2*u) (subuniformParam s)

private theorem rel_meas (hs : s ∈ strip) : Measurable (rel s) :=
  measurable_const.mul ((fitted_density_measurable
    (show subuniformParam s ∈ wideDomain from ⟨strip_pos hs, hs.2⟩)).comp
      (measurable_const.mul measurable_id))

private theorem rel_bound (hs : s ∈ strip) (u : ℝ) : rel s u ∈ Icc (0 : ℝ) 2 := by
  have hp : subuniformParam s ∈ wideDomain := ⟨strip_pos hs, hs.2⟩
  have h : density (2*u) (subuniformParam s) ≤ 1 / (2*s) :=
    wide_fitted_density_peak hp _
  have hi : 1 / (2*s) ≤ 1 :=
    (div_le_iff₀ (by linarith [hs.1])).mpr (by linarith [hs.1])
  unfold rel
  constructor <;> linarith [density_nonneg_wide hp (2*u)]

private theorem rel_eq (hu : u ∈ Ioo (0 : ℝ) 1) (hs : s ∈ strip) (h1 : s < 1) :
    rel s u = exp (gain u s) := by
  have hp := MovingShape.density_pos (strip_pos hs) h1
    (show 2*u ∈ Ioo (0 : ℝ) 2 from ⟨by linarith [hu.1], by linarith [hu.2]⟩)
  rw [gain_eq hu hs, exp_add, exp_log hp, exp_log (by norm_num), mul_comm]
  rfl

private theorem rel_mean (hs : s ∈ strip) (h1 : s < 1) :
    ∫ u, rel s u ∂uniformLaw 0 1 = 1 := by
  let d := fun x ↦ density x (subuniformParam s)
  let := fitted_probability (show subuniformParam s ∈ wideDomain from ⟨strip_pos hs, hs.2⟩)
  have h : ∫ x in Ioo (0 : ℝ) 2, d x = 1 := by
    simpa [d] using (MovingShape.integral_eq (strip_pos hs) h1 (fun _ ↦ 1)).symm
  rw [restrict_Ioo_eq_restrict_Ioc, ← intervalIntegral.integral_of_le (by norm_num)] at h
  rw [show uniformLaw 0 1 = volume.restrict (Ioo (0 : ℝ) 1) by simp [uniformLaw]]
  change (∫ u in Ioo (0 : ℝ) 1, 2 * d (2*u)) = 1
  rw [restrict_Ioo_eq_restrict_Ioc, ← intervalIntegral.integral_of_le zero_le_one,
    intervalIntegral.integral_const_mul, intervalIntegral.mul_integral_comp_mul_left,
    mul_zero, mul_one, h]

private def second (s u : ℝ) := (rel s u - 1 - (1-s) * score u) / (1-s)^2

private theorem second_bound (hs : s ∈ strip) (h1 : s < 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    ‖second s u‖ ≤ 16 * weight u ^ 2 := by
  have h := (rel_bound hs u).2
  rw [rel_eq hu hs h1] at h
  have hh := exp_error h
  obtain ⟨hg, hr⟩ := gain_bounds hu hs
  have hsq := pow_le_pow_left₀ (abs_nonneg _) hg 2
  rw [sq_abs] at hsq
  rw [Real.norm_eq_abs, second, rel_eq hu hs h1, abs_div, abs_of_nonneg (sq_nonneg (1-s)),
    div_le_iff₀ (sq_pos_of_pos (sub_pos.mpr h1))]
  apply abs_le.mpr
  constructor <;> linarith only [hsq, (abs_le.mp hr).1, (abs_le.mp hr).2,
    (abs_le.mp hh).1, (abs_le.mp hh).2]

private theorem second_limit (hu : u ∈ Ioo (0 : ℝ) 1) :
    Tendsto (fun s ↦ second s u) (𝓝[<] 1) (𝓝 (coeff 1 u + score u ^ 2 / 2)) := by
  have hc := (coeff_cont one_pos u).tendsto
  have h := ((analyticAt_rexp (x := 0)).dslope 0).dslope 0
  have he : Tendsto (fun s ↦ exp2 (gain u s)) (𝓝 1) (𝓝 (1 / 2)) := by
    rw [← exp2_zero]
    apply h.continuousAt.tendsto.comp
    simpa only [gain_zero] using (gain_analytic hu one_pos).continuousAt.tendsto
  have hd := ((tendsto_const_nhds (x := score u)).add
    (((tendsto_const_nhds (x := (1 : ℝ))).sub (tendsto_id (x := 𝓝 (1 : ℝ)))).mul hc))
  have ht := hc.add ((hd.pow 2).mul he)
  simp only [sub_self, zero_mul, add_zero, mul_one_div] at ht
  refine (ht.mono_left nhdsWithin_le_nhds).congr' ?_
  filter_upwards [strip_left] with s hs
  rw [second, rel_eq hu hs.1 hs.2]
  change coeff s u + (score u + (1-s)*coeff s u)^2 * exp2 (gain u s) = _
  have hh := exp2_eq (gain u s)
  rw [gain_exact hu] at hh ⊢
  rw [eq_div_iff (sq_pos_of_pos (sub_pos.mpr hs.2)).ne']
  linear_combination -hh

private theorem second_mean (hs : s ∈ strip) (h1 : s < 1) :
    ∫ u, second s u ∂uniformLaw 0 1 = 0 := by
  let := uniformLaw_probability zero_lt_one
  have hi : Integrable (rel s) (uniformLaw 0 1) := by
    apply (integrable_const (2 : ℝ)).mono' (rel_meas hs).aestronglyMeasurable
    exact ae_of_all _ fun u ↦ by
      rw [Real.norm_of_nonneg (rel_bound hs u).1]
      exact (rel_bound hs u).2
  have hj := moments.1.integrable (by norm_num)
  have hk : Integrable (fun u ↦ rel s u - 1) (uniformLaw 0 1) := hi.sub (integrable_const 1)
  unfold second
  rw [integral_div, integral_sub hk (hj.const_mul (1-s)),
    integral_sub hi (integrable_const _), rel_mean hs h1, integral_const_mul, moments.2.1]
  simp

/-- Normalization identifies the mean log coefficient even though only
inward alternatives are used. -/
theorem coeff_mean :
    (∫ u, coeff 1 u ∂uniformLaw 0 1) = -information / 2 := by
  have ht := tendsto_integral_filter_of_dominated_convergence (μ := uniformLaw 0 1)
    (l := 𝓝[<] (1 : ℝ)) (F := second) (f := fun u ↦ coeff 1 u + score u ^ 2 / 2)
    (fun u ↦ 16 * weight u ^ 2)
    (by
      filter_upwards [strip_left] with s hs
      have hm := rel_meas hs.1
      have hm' := score_measurable
      apply Measurable.aestronglyMeasurable
      unfold second
      fun_prop)
    (strip_left.mono fun _ hs ↦ unit_ae.mono fun _ hu ↦ second_bound hs.1 hs.2 hu)
    (weight_integrable.const_mul 16) (unit_ae.mono fun _ ↦ second_limit)
  have hz := tendsto_nhds_unique ht
    (tendsto_const_nhds.congr' (strip_left.mono fun _ hs ↦ (second_mean hs.1 hs.2).symm))
  have hi := moments.1.integrable_sq
  rw [integral_add (coeff_int (by norm_num [strip])) (hi.div_const 2), integral_div] at hz
  have hI := moments.2.2
  rw [variance_eq_integral score_measurable.aemeasurable, moments.2.1] at hI
  simp only [sub_zero] at hI
  linarith

end Asymptotics.TukeyLambdaRegular.Alias
end
end
