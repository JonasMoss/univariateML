module

public import Asymptotics.Families.GenBetaGammaAffinity
public import Asymptotics.Families.GenBetaFixedEmpirical
public import Asymptotics.Face.BoundProbability
import all Asymptotics.Families.GenBetaFixedEmpirical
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
  obtain ⟨a, ha, G, hG, hc⟩ := BetaEmpirical.excludes_event s hm hi
    (window hq hr (by norm_num) (by norm_num)) (window hq hr (by norm_num) (by norm_num)) hη
  obtain ⟨b, hb, H, hH, hd⟩ := BetaEmpirical.excludes_envelope s hm hi
    measurable_log.neg (integrable_log_distance hq hr).neg hη
  have hG' : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := hG
  have hH' : ∀ᶠ i in highProbability P, i.2 ∈ H i.1 := hH
  have hpos : ∀ᶠ i in highProbability P, ∀ j : ℕ, 0 < s.obs j i.2 := by
    have hp : ∀ᵐ ω ∂P, ∀ j : ℕ, 0 < s.obs j ω := ae_all_iff.mpr fun j ↦
      ((s.law j).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
        (ae_pos_gammaMeasure q r)
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr (fun _ ↦ (ae_iff.mp hp).symm)
  refine ⟨min a b, lt_min ha hb, ?_⟩
  filter_upwards [hG', hH', hpos] with i h₁ h₂ hp v hv
  have hvm : Measurable (logKernel v) := by unfold logKernel; fun_prop
  obtain ⟨hvi, hvn⟩ := GenBetaFixed.mass (hD hv)
  have hri := ratio_integrable hq hr (hD hv)
  rw [ratio, integrable_indicator_iff measurableSet_Ioi] at hri
  have hpos' (j : Fin i.1) : 0 < s.obs j i.2 := hp j
  unfold sampleLogLikelihood
  rw [← Fin.sum_univ_eq_sum_range (fun j ↦ logKernel v (s.obs j i.2)) i.1,
    ← Fin.sum_univ_eq_sum_range (fun j ↦ log (gammaPDFReal q r (s.obs j i.2))) i.1]
  rcases lt_or_ge 1 (v 2) with h|h
  · exact (hc i.1 i.2 h₁ 0 (logKernel v) hpos' hvm
      (GenBetaEndpointGlobal.kernel_strict (hD hv) h).concaveOn hvi hvn hri
      (hgap v hv)).trans
      (sub_le_sub_left (mul_le_mul_of_nonneg_left (min_le_left _ _) (Nat.cast_nonneg _)) _)
  have hm' := GenBetaFixed.decreasing (hD hv) h
  exact (hd i.1 i.2 h₂ (logKernel v) hpos' hvm (GenBetaFixed.levels hm')
    (GenBetaFixed.envelope hm' hvi hvn) hvi hvn hri (hgap v hv)).trans
    (sub_le_sub_left (mul_le_mul_of_nonneg_left (min_le_right _ _) (Nat.cast_nonneg _)) _)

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
