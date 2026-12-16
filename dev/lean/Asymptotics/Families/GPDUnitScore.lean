module

public import Asymptotics.Endpoint.UnitSpacing
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Threshold.JumpJoint
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Endpoint.PowerBeta

set_option linter.style.header false

/-!
# Uniform GPD gap and shape experiment

At unit width the distance D is uniform. The unconstrained step is the
normalized sum of 1 + log D. Its Gaussian limit is independent of the
minimum distance, even though the score is unbounded there.

## Deviations

The score theorem has no estimation assumptions. The second theorem
is conditional on profile bounds for the supplied estimates. Establishing
those bounds for global fits is a separate problem. Width is normalized.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem unit_iic {t : ℝ} (ht : 0 < t) (ht' : t ≤ 1) :
    (distanceLaw 1).real (Iic t) = t := by
  let := distanceLaw_probability one_pos
  have hatom : (distanceLaw 1) {t} = 0 := by
    let := Threshold.exp_nullSingleton (a := 1)
    rw [distanceLaw, Measure.map_apply (by fun_prop) (measurableSet_singleton _)]
    exact measure_mono_null (t := {-Real.log t}) (fun x hx ↦ by
      change Real.exp (-x) = t at hx
      simp [← hx]) (measure_singleton _)
  have he : (distanceLaw 1).real (Iic t) = (distanceLaw 1).real (Iio t) := by
    rw [measureReal_def, measureReal_def]
    congr 1
    apply measure_congr
    have h : ∀ᵐ d ∂distanceLaw 1, d ≠ t := by simpa [ae_iff] using hatom
    filter_upwards [h] with d hd
    exact le_iff_lt_or_eq.trans (by simp [hd])
  rw [he, distanceLaw_tail one_pos ht ht', Real.rpow_one]

theorem uniform_distance : distanceLaw 1 = volume.restrict (Ioc (0 : ℝ) 1) := by
  let := distanceLaw_probability one_pos
  have hd : ∀ᵐ d ∂distanceLaw 1, 0 < d := by
    rw [distanceLaw, ae_map_iff (by fun_prop) measurableSet_Ioi]
    exact ae_of_all _ fun _ ↦ Real.exp_pos _
  apply Measure.ext_of_Iic
  intro t
  have hint : Iic t ∩ Ioc (0 : ℝ) 1 = Ioc 0 (min t 1) := by
    ext d
    simp only [mem_inter_iff, mem_Iic, mem_Ioc, le_min_iff]
    tauto
  rw [Measure.restrict_apply measurableSet_Iic, hint, Real.volume_Ioc, sub_zero]
  by_cases ht : 0 < t
  · have he : (distanceLaw 1).real (Iic t) = min t 1 := by
      rcases le_total t 1 with h | h
      · rw [min_eq_left h, unit_iic ht h]
      rw [min_eq_right h]
      refine le_antisymm ?_ ((unit_iic one_pos le_rfl).ge.trans
        (measureReal_mono (Iic_subset_Iic.mpr h)))
      simp
    rw [← he, ofReal_measureReal]
  · rw [ENNReal.ofReal_of_nonpos ((min_le_left _ _).trans (not_lt.mp ht))]
    apply measure_mono_null _ (ae_iff.mp hd)
    exact fun d h h' ↦ ht (h'.trans_le h)

/-- The unit-width model satisfies both hypotheses of the spacing and log trials. -/
theorem uniform_edge : Edge.EdgeLaw (distanceLaw 1) 1 1 ∧
    Edge.EdgeDensity (distanceLaw 1) 1 1 (fun _ ↦ 1) := by
  constructor
  · refine ⟨one_pos, one_pos, ?_, ?_⟩
    · rw [uniform_distance]
      exact (ae_restrict_mem measurableSet_Ioc).mono fun _ h ↦ h.1
    apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
      (gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1))] with t ht ht'
    change 0 < t at ht
    rw [unit_iic ht ht'.le, Real.rpow_one, div_self ht.ne']
  · refine ⟨measurable_const, fun _ ↦ zero_le_one, ⟨1, one_pos, ?_⟩, ?_⟩
    · simp [uniform_distance, Measure.restrict_restrict measurableSet_Ioc]
    · simp

private theorem unit_slope :
    Tendsto (fun t : ℝ ↦ cdf (distanceLaw 1) (0 + t) / t) (𝓝[>] 0) (𝓝 1) := by
  let := distanceLaw_probability one_pos
  simpa [cdf_eq_real] using uniform_edge.1.tail

/-- The second coordinate is minus the efficient step. -/
theorem uniform_gap_score (s : IIDSample P (powerBetaLaw 1)) :
    let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * Threshold.sampleMin (distanceSample s) n w,
        normalizedScore (distanceSample s) (distanceScore 1) n w)) atTop id (fun _ ↦ P)
      ((expMeasure 1).prod (gaussianReal 0 1)) := by
  let := distanceLaw_probability one_pos
  let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
  have h : HasLaw (fun d ↦ -Real.log d) (expMeasure 1) (distanceLaw 1) :=
    ⟨by fun_prop, distance_log_law 1⟩
  have hm : (∫ d, distanceScore 1 d ∂distanceLaw 1) = 0 := by
    unfold distanceScore
    rw [integral_sub ((h.memLp (Threshold.exponential_moments one_pos).1).integrable one_le_two)
      (integrable_const _), h.integral_eq, (Threshold.exponential_moments one_pos).2.1,
      integral_const, probReal_univ, one_smul, sub_self]
  simpa only [sub_zero, one_pow, inv_one, Real.toNNReal_one] using
    Threshold.jump_score_joint (distanceSample s) one_pos unit_slope (distanceScore 1)
      (distanceScore_measurable 1) (distanceScore_memLp one_pos) hm (distanceScore_limit one_pos s)

open UnitProfile

/-- Gap, depth, clearance, and exact selection on the normalized scale.
The unused regular coordinate of the common report is identically zero. -/
theorem uniform_of_profile (s : IIDSample P (powerBetaLaw 1))
    (m : EstimatorSequence Ω (ℝ × ℝ)) :
    let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
    let D := distanceSample s
    let z := fun n w ↦ -normalizedScore D (distanceScore 1) n w
    let t := rootNError (shapeEstimate m) 1
    let c := fun (n : ℕ) w ↦ (n : ℝ) * Real.sqrt n *
      (endpointEstimate m n w - (1 - Threshold.sampleMin D n w))
    Approximates P z 0 t c 0 0 →
    TendstoInDistribution (fun (n : ℕ) w ↦
      report ((n : ℝ) * Threshold.sampleMin D n w) (t n w) 0 (c n w))
      atTop (fun u : ℝ × ℝ ↦ limit 0 (u.1, -u.2, 0)) (fun _ ↦ P)
        ((expMeasure 1).prod (gaussianReal 0 1)) ∧
    Tendsto (fun n ↦ P {w | t n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | c n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | ¬ (c n w = 0 ↔ t n w = 0)}) atTop (𝓝 0) := by
  intro _ D z t c hc
  have hz : HasLaw (fun x : ℝ ↦ -x) (gaussianReal 0 1) (gaussianReal 0 1) :=
    ⟨by fun_prop, by rw [gaussianReal_map_neg, neg_zero]⟩
  exact of_product (l := fun _ ↦ 0) (t := t) (c := c) (y := 0)
    (uniform_gap_score s) continuous_neg continuous_const one_ne_zero hz hc
    (fun n ↦ (((shapeEstimate_measurable m n).sub_const 1).const_smul
      (Real.sqrt (n : ℝ))).aemeasurable)
    (fun _ ↦ aemeasurable_const)
    (fun n ↦ ((endpointEstimate_measurable m n).aemeasurable.sub
      (aemeasurable_const.sub (Threshold.aemeasurable_sampleMin D n))).const_mul _)

end Asymptotics.Endpoint.GPDJoint

end
