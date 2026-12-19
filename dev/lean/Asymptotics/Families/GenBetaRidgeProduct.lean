module

public import Asymptotics.Families.GenBetaRidgeSelection

set_option linter.style.header false

/-! # The marginal product rate limit at the exponential ridge

Uniform control of both maximizing coordinates places the product rate
within a vanishing root-n error of the reflected exponential mean statistic.
This gives the standard normal limit for every measurable choice.

## Deviations

The observations are standardized. Only the product rate needs a measurable
choice, and it suffices to be a maximizing coordinate with high probability.
No independence from the winning power is asserted.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem reflected_mean (s : IIDSample P (expMeasure 1)) :
    TendstoInDistribution (fun n w ↦ -rootNError (empiricalMean s id) (1:ℝ)⁻¹ n w)
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  have h : TendstoInDistribution (rootNError (empiricalMean s id) (1:ℝ)⁻¹) atTop id
      (fun _ ↦ P) (gaussianReal 0 1) := by
    simpa using Threshold.exponential_mean_limit one_pos s
  have ht := h.continuous_comp continuous_neg
  refine ⟨ht.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Function.comp_id, gaussianReal_map_neg, neg_zero, Measure.map_id] using! ht.tendsto

theorem product_approx (s : IIDSample P (expMeasure 1)) (l : ℕ → Ω → ℝ)
    (hw : ∀ᶠ i in highProbability P, ∃ a q : ℝ,
      Winner (fun j : Fin i.1 ↦ s.obs j i.2) a (l i.1 i.2) q) :
    TendstoInMeasure P (fun n w ↦ rootNError l 1 n w -
      -rootNError (empiricalMean s id) (1:ℝ)⁻¹ n w) atTop (fun _ ↦ 0) := by
  obtain ⟨err,he,_,hs⟩ := selection s
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have ht : ∀ᶠ n in atTop, err n < ε^2 / 4 :=
    he.eventually (gt_mem_nhds (by positivity))
  have h : ∀ᶠ i in highProbability P, |rootNError l 1 i.1 i.2 -
      -rootNError (empiricalMean s id) (1:ℝ)⁻¹ i.1 i.2| < ε := by
    filter_upwards [hw, hs 1 one_pos, highProbability_atTop P ht,
      highProbability_atTop P (eventually_gt_atTop 0)] with i hw' hsel herr hn
    obtain ⟨a,q,hw''⟩ := hw'
    have hc := (hsel.2 a _ q hw'').comparison.coordinates
    rw [← bulk_eq s hn, rootNError, smul_eq_mul]
    apply (sq_lt_sq₀ (abs_nonneg _) hε.le).mp
    rw [sq_abs]
    exact lt_of_le_of_lt (le_trans (le_add_of_nonneg_right (sq_nonneg _)) hc) (by linarith)
  simpa only [not_lt, sub_zero, Real.norm_eq_abs] using highProbability_iff.mp h

/-- Every measurable product rate attaining the maximum with high probability
has a standard Gaussian root-n limit. -/
theorem product_limit (s : IIDSample P (expMeasure 1)) (l : ℕ → Ω → ℝ)
    (hm : ∀ n, AEMeasurable (l n) P)
    (hw : ∀ᶠ i in highProbability P, ∃ a q : ℝ,
      Winner (fun j : Fin i.1 ↦ s.obs j i.2) a (l i.1 i.2) q) :
    TendstoInDistribution (rootNError l 1) atTop id (fun _ ↦ P) (gaussianReal 0 1) :=
  limit_of_sub_tendstoInMeasure (reflected_mean s)
    (fun n ↦ ((hm n).sub_const 1).const_mul (sqrt n)) (product_approx s l hw)

end Asymptotics.GenBetaRidge
end
