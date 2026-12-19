module

public import Asymptotics.Families.GenBetaGammaAffinity
public import Asymptotics.Families.GenBetaFixedEmpirical
public import Asymptotics.Face.BoundProbability
import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # Excluding generalized beta trials under a gamma law

A uniform affinity gap controls every finite trial simultaneously.
Apply the log-concave likelihood comparison above upper shape one
and the monotone density envelope below or at one. The gamma law has
an integrable log density and positive mass on both reference intervals.

## Deviations

The affinity gap is an input. Observations are positive log distances
and only finite positive parameter triples enter this comparison.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaGamma

open GenBetaPowerLocal GenBetaMoving Face
open TauCeti.Probability (ae_pos_gammaMeasure)
variable {q r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem window (hq : 0 < q) (hr : 0 < r) {a b : ℝ} (ha : 0 < a) (hab : a < b) :
    0 < gammaMeasure q r (Ioo a b) := by
  by_contra! h
  have hz : gammaMeasure q r (Ioo a b) = 0 := le_antisymm h bot_le
  rw [gammaMeasure, withDensity_apply _ measurableSet_Ioo] at hz
  have H := (lintegral_eq_zero_iff'
    ((measurable_gammaPDFReal q r).ennreal_ofReal.aemeasurable)).mp hz
  have HH : ∀ᵐ x ∂volume.restrict (Ioo a b), False := by
    filter_upwards [H, ae_restrict_mem (μ := volume) measurableSet_Ioo] with x hx hx'
    exact (ENNReal.ofReal_pos.mpr (gammaPDFReal_pos hq hr (ha.trans hx'.1))).ne' hx
  have hz' : volume (Ioo a b) = 0 := by
    simpa [Measure.restrict_apply_univ] using ae_iff.mp HH
  rw [Real.volume_Ioo] at hz'
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hz'

theorem integrable_log_distance (hq : 0 < q) (hr : 0 < r) :
    Integrable log (gammaMeasure q r) := by
  apply (integrable_norm_iff Real.measurable_log.aestronglyMeasurable).mp
  simpa only [pow_one, Real.norm_eq_abs] using GenBetaGammaScore.integrable_abs_log_pow hq hr 1

theorem integrable_log_truth (hq : 0 < q) (hr : 0 < r) :
    Integrable (fun x ↦ log (gammaPDFReal q r x)) (gammaMeasure q r) := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have hi : Integrable (fun x ↦ x) (gammaMeasure q r) := by
    simpa only [pow_one] using GenBetaGammaScore.integrable_pow hq hr 1
  refine (((integrable_const (log (r ^ q / Real.Gamma q))).add
    ((integrable_log_distance hq hr).const_mul (q - 1))).sub (hi.const_mul r)).congr ?_
  filter_upwards [ae_pos_gammaMeasure q r] with x hx
  exact (gamma_log hq hr hx).symm

theorem excludes (hq : 0 < q) (hr : 0 < r) (s : IIDSample P (gammaMeasure q r))
    {D : Set V} (hD : D ⊆ positiveDomain) {η : ℝ} (hη : 0 < η)
    (hgap : ∀ v ∈ D, (∫ x in Ioi 0, exp ((logKernel v x - log (gammaPDFReal q r x)) / 2)
      ∂gammaMeasure q r) ≤ 1 - η) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ v ∈ D,
      sampleLogLikelihood s (fun y v ↦ logKernel v y) i.1 i.2 v ≤
        (∑ j ∈ Finset.range i.1, log (gammaPDFReal q r (s.obs j i.2))) - i.1 * δ := by
  let _ := isProbabilityMeasure_gammaMeasure hq hr
  have hm : Measurable (fun x ↦ log (gammaPDFReal q r x)) :=
    Real.measurable_log.comp (measurable_gammaPDFReal q r)
  have hi := integrable_log_truth hq hr
  obtain ⟨δ, hδ, G, hG, hc⟩ := GenBetaFixed.kernel_gap s hm hi
    (integrable_log_distance hq hr).neg (window hq hr (by norm_num) (by norm_num))
    (window hq hr (by norm_num) (by norm_num)) hη
  have hG' : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := hG
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [hG', s.highProbability_obs measurableSet_Ioi (ae_pos_gammaMeasure q r)]
    with i h₁ hp v hv
  have hri := ratio_integrable hq hr (hD hv)
  rw [ratio, integrable_indicator_iff measurableSet_Ioi] at hri
  unfold sampleLogLikelihood
  rw [← Fin.sum_univ_eq_sum_range (fun j ↦ logKernel v (s.obs j i.2)) i.1,
    ← Fin.sum_univ_eq_sum_range (fun j ↦ log (gammaPDFReal q r (s.obs j i.2))) i.1]
  exact hc i.1 i.2 h₁ (fun j ↦ hp j) v (hD hv) hri (hgap v hv)

theorem excludes_of_ratio (hq : 0 < q) (hr : 0 < r) (s : IIDSample P (gammaMeasure q r))
    {D : Set V} (hD : D ⊆ positiveDomain) {η : ℝ} (hη : 0 < η)
    (hgap : ∀ v ∈ D, (∫ x, ratio q r v x ∂gammaMeasure q r) ≤ 1 - η) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ v ∈ D,
      sampleLogLikelihood s (fun y v ↦ logKernel v y) i.1 i.2 v ≤
        (∑ j ∈ Finset.range i.1, log (gammaPDFReal q r (s.obs j i.2))) - i.1 * δ := by
  refine excludes hq hr s hD hη fun v hv ↦ ?_
  simpa only [ratio, integral_indicator measurableSet_Ioi] using hgap v hv

end Asymptotics.GenBetaGamma
end
