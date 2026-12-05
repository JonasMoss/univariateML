module

public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Families.SupportMixedFit

set_option linter.style.header false
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportExtremePlugIn

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A tight random variable multiplied by a deterministic vanishing factor
converges to zero in probability. No independence is required. -/
theorem mul_vanishing {X : ℕ → Ω → ℝ} (hX : BoundedInProbability P X)
    {a : ℕ → ℝ} (ha : Tendsto a atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ a n*X n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := hX η hη
  have hA0 : Tendsto (fun n ↦ |a n| * R) atTop (𝓝 0) := by simpa using ha.abs.mul_const R
  have hA := hA0.eventually (Iio_mem_nhds hε)
  filter_upwards [hT,hA] with n hn hA
  apply (measure_mono ?_).trans_lt hn
  intro w hw
  change ε≤‖a n*X n w-0‖ at hw
  change R<‖X n w‖
  by_contra! h
  rw [sub_zero,Real.norm_eq_abs,abs_mul] at hw
  rw [Real.norm_eq_abs] at h
  exact (not_lt_of_ge (hw.trans (mul_le_mul_of_nonneg_left h (abs_nonneg _)))) hA

/-- At any edge exponent below two the extreme estimator error is
negligible on the regular root-sample-size scale. -/
theorem minimum_rootN_negligible {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (he : Edge.EdgeLaw ν c α) (hα : α<2) (s : IIDSample P ν) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (n:ℝ)*Threshold.sampleMin s n w)
      atTop (fun _ ↦ 0) := by
  let := Threshold.weibullExtremeLaw_probability (α:=α) he.coefficient_pos
  have h := SupportEdge.minimum_limit he s
  have ht := boundedInProbability_of_limit h
  have hpow : Tendsto (fun n : ℕ ↦ (n:ℝ)^((1/2:ℝ)-α⁻¹)) atTop (𝓝 0) := by
    have hh : (1/2:ℝ)<α⁻¹ := by
      rw [inv_eq_one_div]
      apply (lt_div_iff₀ he.exponent_pos).mpr
      linarith
    convert (tendsto_rpow_neg_atTop (sub_pos.mpr hh)).comp tendsto_natCast_atTop_atTop using 1
    ext n
    simp only [Function.comp_apply]
    congr 1
    ring
  have H := mul_vanishing ht hpow
  apply H.congr' _ (EventuallyEq.rfl)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply ae_of_all
  intro w
  have hn' : (0:ℝ)<n := by exact_mod_cast hn
  dsimp only
  rw [show (n:ℝ)^((1/2:ℝ)-α⁻¹)*((n:ℝ)^α⁻¹*Threshold.sampleMin s n w)=
      ((n:ℝ)^((1/2:ℝ)-α⁻¹)*(n:ℝ)^α⁻¹)*Threshold.sampleMin s n w by ring,
    ← Real.rpow_add hn',sub_add_cancel,← Real.sqrt_eq_rpow]

end Asymptotics.SupportExtremePlugIn
