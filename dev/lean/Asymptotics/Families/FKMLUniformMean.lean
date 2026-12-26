module

public import Asymptotics.Families.FKMLUniformCoeff
import all Asymptotics.Families.FKMLUniformScore
import all Asymptotics.Families.TukeyAliasMean
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform FKML fixed-support curvature

## Deviations
Unit support. The angle between the two inward shape directions is arbitrary.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone
open TukeyLambdaRegular

local notation "U" => (uniformLaw 0 1)
local instance : IsProbabilityMeasure U := uniformLaw_probability zero_lt_one

variable (k : Box) {u : ℝ}

theorem lin_mem : MemLp (lin k) 2 U :=
  (left_moments.1.const_mul (a k)).add (right_moments.1.const_mul (b k))

theorem lin_mean : (∫ u, lin k u ∂U) = 0 := by
  unfold lin
  rw [integral_add ((left_moments.1.integrable (by norm_num)).const_mul _)
    ((right_moments.1.integrable (by norm_num)).const_mul _), integral_const_mul,
    integral_const_mul, left_moments.2.1, right_moments.2.1]
  ring

theorem lin_sq : (∫ u, lin k u ^ 2 ∂U) = energy (dir k) := by
  have h := variance_add (left_moments.1.const_mul (a k)) (right_moments.1.const_mul (b k))
  rw [variance_const_mul, variance_const_mul, covariance_const_mul_left,
    covariance_const_mul_right, cross, left_moments.2.2, right_moments.2.2] at h
  change Var[lin k; U] = _ at h
  rw [variance_eq_sub (lin_mem k), lin_mean] at h
  simp only [Pi.pow_apply, zero_pow (by decide : 2 ≠ 0), sub_zero] at h
  rw [h]
  simp [energy, dir]
  ring

private def residual (k : Box) (u : ℝ) :=
  (rel k u - 1 - radius k * lin k u) / radius k ^ 2

private theorem residual_bound (hu : u ∈ Ioo (0 : ℝ) 1) (ht : 0 < radius k) :
    ‖residual k u‖ ≤ 4 * Alias.weight u ^ 2 := by
  obtain ⟨hl, hr⟩ := log_linear k hu
  have he := Alias.exp_error (x := log (rel k u)) (by rwa [exp_log (rel_pos k hu)])
  rw [exp_log (rel_pos k hu)] at he
  have hh := pow_le_pow_left₀ (abs_nonneg _) hl 2
  rw [sq_abs] at hh
  rw [residual, Real.norm_eq_abs, abs_div, abs_of_nonneg (sq_nonneg (radius k)),
    div_le_iff₀ (sq_pos_of_pos ht), abs_le]
  constructor <;> linarith [(abs_le.mp he).1, (abs_le.mp he).2,
    (abs_le.mp (log_bound k hu)).1, (abs_le.mp (log_bound k hu)).2]

private theorem residual_mean : (∫ u, residual k u ∂U) = 0 := by
  have hi := Integrable.of_integral_ne_zero ((rel_mass k).trans_ne one_ne_zero)
  have hj := (lin_mem k).integrable (by norm_num)
  have hk : Integrable (fun u ↦ rel k u - 1) U := hi.sub (integrable_const 1)
  unfold residual
  rw [integral_div, integral_sub hk (hj.const_mul _), integral_sub hi (integrable_const _),
    rel_mass, integral_const_mul, lin_mean]
  simp

private theorem residual_limit (ht : radius k = 0) (hu : u ∈ Ioo (0 : ℝ) 1) :
    Tendsto (fun n ↦ residual (approx k n) u) atTop (𝓝 (coeff k u + lin k u ^ 2 / 2)) := by
  have hc := ((continuous_coeff u).tendsto k).comp (approx_limit k)
  have hr := (radius_cont.tendsto k).comp (approx_limit k)
  have hl : Tendsto (fun n ↦ lin (approx k n) u) atTop (𝓝 (lin k u)) := tendsto_const_nhds
  have hg : Tendsto (fun n ↦ log (rel (approx k n) u)) atTop (𝓝 0) := by
    simp_rw [exact_gain _ hu]
    simpa only [ht, zero_mul, zero_pow (by decide : 2 ≠ 0), add_zero] using!
      (hr.mul hl).add ((hr.pow 2).mul hc)
  have he := (((analyticAt_rexp (x := 0)).dslope 0).dslope 0).continuousAt.tendsto.comp hg
  change Tendsto (fun n ↦ Alias.exp2 (log (rel (approx k n) u))) atTop
    (𝓝 (Alias.exp2 0)) at he
  rw [Alias.exp2_zero] at he
  have h := hc.add (((hl.add (hr.mul hc)).pow 2).mul he)
  rw [ht, zero_mul, add_zero, mul_one_div] at h
  refine h.congr fun n ↦ ?_
  let j := approx k n
  change coeff j u + (lin j u + radius j * coeff j u) ^ 2 * Alias.exp2 (log (rel j u)) = _
  have hh := Alias.exp2_eq (log (rel j u))
  rw [exp_log (rel_pos j hu)] at hh
  rw [exact_gain j hu] at hh ⊢
  rw [residual, eq_div_iff (sq_pos_of_pos (approx_pos k n)).ne']
  linear_combination -hh

theorem curvature (ht : radius k = 0) :
    (∫ u, coeff k u ∂U) = -energy (dir k) / 2 := by
  have h := tendsto_integral_filter_of_dominated_convergence (μ := U)
    (l := atTop) (F := fun n ↦ residual (approx k n))
    (f := fun u ↦ coeff k u + lin k u ^ 2 / 2)
    (fun u ↦ 4 * Alias.weight u ^ 2)
    (by
      filter_upwards with n
      have hm : Measurable (rel (approx k n)) := density_measurable (dom _)
      apply Measurable.aestronglyMeasurable
      unfold residual lin right left
      fun_prop)
    (Eventually.of_forall fun n ↦ Alias.unit_ae.mono fun _ hu ↦
      residual_bound _ hu (approx_pos k n))
    (Alias.weight_integrable.const_mul 4) (Alias.unit_ae.mono fun _ ↦ residual_limit k ht)
  have hz := tendsto_nhds_unique h
    (tendsto_const_nhds.congr (fun n ↦ (residual_mean (approx k n)).symm))
  have hi := (Alias.weight_integrable.const_mul 2).mono'
    (coeff_meas k).aestronglyMeasurable (ae_of_all _ (coeff_bound k))
  rw [integral_add hi ((lin_mem k).integrable_sq.div_const 2), integral_div, lin_sq] at hz
  linarith

def bias (k : Box) := (∫ u, coeff k u ∂U) + energy (dir k) / 2

theorem bias_cont : Continuous bias := by
  have hi : Continuous (fun k ↦ ∫ u, coeff k u ∂U) := by
    apply continuous_iff_continuousAt.mpr
    intro k
    exact tendsto_integral_filter_of_dominated_convergence (F := coeff)
      (fun u ↦ 2 * Alias.weight u ^ 2)
      (Eventually.of_forall fun j ↦ (coeff_meas j).aestronglyMeasurable)
      (Eventually.of_forall fun j ↦ ae_of_all _ (coeff_bound j))
      (Alias.weight_integrable.const_mul 2)
      (ae_of_all _ fun u ↦ (continuous_coeff u).tendsto k)
  unfold bias energy
  simp only [dir, Bool.false_eq_true, ite_false, ite_true]
  fun_prop

theorem bias_small {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, ∀ k : Box, radius k < δ → |bias k| < ε := by
  obtain ⟨δ, hd, h⟩ := Metric.uniformContinuous_iff.mp
    (CompactSpace.uniformContinuous_of_continuous bias_cont) ε he
  refine ⟨δ, hd, fun k hk ↦ ?_⟩
  let j : Box := (⟨0, by simp⟩, k.2)
  have hj : radius j = 0 := rfl
  have hz : bias j = 0 := by rw [bias, curvature _ hj];ring
  have hdist : dist k j < δ := by
    rw [Prod.dist_eq]
    change max (dist (radius k) 0) (dist k.2 k.2) < δ
    simpa [Real.dist_eq, abs_of_nonneg (show 0 ≤ radius k from k.1.2.1), hd] using
      (max_lt hk hd)
  simpa [hz, Real.dist_eq] using h hdist

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (X : IIDSample P U)

theorem uniform_law : ∀ᵐ w ∂P, ∀ ε > 0, ∀ᶠ n : ℕ in atTop, ∀ k : Box,
    |empiricalMean X (coeff k) n w - ∫ u, coeff k u ∂U| < ε := by
  have h := X.uniform_strong_law (fun u ↦ continuous_coeff u)
    coeff_meas (Alias.weight_integrable.const_mul 2) (fun u k ↦ coeff_bound k u)
  filter_upwards [h] with w hw ε he
  filter_upwards [hw ε he] with n hn j
  rw [← Real.norm_eq_abs]
  exact hn j

end Asymptotics.FKMLGlobal.Uniform.Cone
