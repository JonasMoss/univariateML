module

public import Asymptotics.Families.GEVUnitBalance
public import Asymptotics.Families.GEVUnitScore
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Families.GEVHeldChordLAN
import all Asymptotics.Endpoint.GEVModel
import all Asymptotics.Endpoint.UnitLimit

set_option linter.style.header false

/-!
# The held-scale direction at the GEV lower bound

At fixed physical scale a, the distance scale is a times the exponent.
The fixed-endpoint tangent in nuisance coordinates is therefore (a,1).
Projection gives a scalar Gaussian independent of the maximum gap.

## Deviations

The joint score limit is unconditional. The estimator limit needs a
likelihood comparison at the winning exponent. Existence, consistency
and the endpoint balance are proved separately. GEVUnitGlobal proves
the comparisons for every measurable exact selector.
-/

@[expose] public section

open Set Real Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a e : ℝ}

noncomputable def step (s : IIDSample P (distanceLaw a 1)) (n : ℕ) (w : Ω) : ℝ :=
  let z := normalizedScore s (nuisanceScore a 1) n w
  (a * z 0 + z 1) / heldChordInformation a 1 a

theorem joint_score (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) * Threshold.sampleMin s n w, step s n w)) atTop id (fun _ ↦ P)
        ((expMeasure a⁻¹).prod (gaussianReal 0 (1 / heldChordInformation a 1 a).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  have h := unit_gap_score ha s
  simp only [normalizedScore, unitStep] at h
  have H := heldChord_project_joint a s (Y := fun n w ↦ n * Threshold.sampleMin s n w)
    (R := expMeasure a⁻¹) (by simpa only [normalizedScore, map_smul, map_sum] using h)
  simpa only [heldChordInfluence_cancel_one_le ha le_rfl,
    heldChordInfluence_law_one_le ha le_rfl, step] using H

/-- The two gain comparisons. The first uses the zero-depth fit,
the second a positive-clearance trial. -/
def GainBounds (s : IIDSample P (distanceLaw a 1)) (M : EstimatorSequence Ω Param) : Prop :=
  ∀ δ > (0 : ℝ), ∀ᶠ nw in highProbability P,
    let z := step s nw.1 nw.2
    let t := depth M nw.1 nw.2
    let U := 2 * z * t - t ^ 2 + δ * (t + t ^ 2)
    0 ≤ U ∧ (max z 0) ^ 2 ≤ U + δ

theorem depth_zero (M : EstimatorSequence Ω Param) {n : ℕ} (hn : 0 < n) (w : Ω) :
    depth M n w = 0 ↔ (M.estimate n w).2.2 = -1 := by
  simp only [depth, exponent, chart, mul_eq_zero,
    (by positivity : sqrt (n : ℝ) ≠ 0), false_or, sub_eq_zero]
  by_cases hξ : (M.estimate n w).2.2 = 0
  · norm_num [hξ]
  rw [div_eq_iff hξ, one_mul, eq_comm]

omit [IsProbabilityMeasure P] in
theorem offset_zero (ha : 0 < a) (e : ℝ) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) {n : ℕ} (hn : 0 < n) (w : Ω) :
    offset e s M n w = 0 ↔ (chart (M.estimate n w)).1 = e - Threshold.sampleMin s n w := by
  simp only [offset, clearance, div_eq_zero_iff, ha.ne',
    or_false, mul_eq_zero, (by positivity : (n : ℝ) ≠ 0),
    (by positivity : sqrt (n : ℝ) ≠ 0), false_or]
  constructor <;> intro h' <;> linarith

/-- Common selection law for a scalar projected score and the endpoint.
The hold determines the information and the proof of approximation. -/
theorem limit_of_profile (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) {J : ℝ} {z : ℕ → Ω → ℝ} (hJ : 0 < J)
    (hs : let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
          TendstoInDistribution (fun (n : ℕ) w ↦
            ((n : ℝ) * Threshold.sampleMin s n w, z n w)) atTop id (fun _ ↦ P)
            ((expMeasure a⁻¹).prod (gaussianReal 0 (1 / J).toNNReal)))
    (h : Approximates P z (fun _ _ ↦ 0) (depth M) (offset e s M) (fun _ _ ↦ 0) 0) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (fun (n : ℕ) w ↦ report ((n : ℝ) * Threshold.sampleMin s n w)
      (depth M n w) 0 (offset e s M n w)) atTop
        (fun q : ℝ × ℝ ↦ limit 0 (q.1,q.2,0)) (fun _ ↦ P)
        ((expMeasure a⁻¹).prod (gaussianReal 0 (1 / J).toNNReal)) ∧
    Tendsto (fun n ↦ P {w | (M.estimate n w).2.2 = -1}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | (chart (M.estimate n w)).1 = e - Threshold.sampleMin s n w})
      atTop (𝓝 (1 / 2)) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  have hm : Measurable chart := by unfold chart; fun_prop
  have ht (n : ℕ) : AEMeasurable (depth M n) P :=
    ((((hm.comp (M.measurable_estimate n)).aemeasurable).snd.snd.sub_const 1).const_mul _)
  have hc (n : ℕ) : AEMeasurable (offset e s M n) P :=
    (((Threshold.aemeasurable_sampleMin s n).add
      (((hm.comp (M.measurable_estimate n)).aemeasurable).fst.sub_const e)).const_mul _).div_const _
  have hv := Real.toNNReal_pos.mpr (one_div_pos.mpr hJ)
  have hz : HasLaw id (gaussianReal 0 (1 / J).toNNReal)
      (gaussianReal 0 (1 / J).toNNReal) :=
    ⟨measurable_id.aemeasurable, Measure.map_id⟩
  obtain ⟨hl,h₁,h₂,_⟩ := of_product hs continuous_id
    (continuous_const (y := (0 : ℝ))) hv.ne' hz h ht (fun _ ↦ aemeasurable_const) hc
  refine ⟨hl, h₁.congr' ?_, h₂.congr' ?_⟩
  · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    apply congrArg P
    ext w
    exact depth_zero M hn w
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply congrArg P
  ext w
  exact offset_zero ha e s M hn w

theorem limit_of_gain (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    (M : EstimatorSequence Ω Param) (hf : FitsAt e (heldChordDomain a 1 true) s M)
    (hg : GainBounds s M) :
    let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
    TendstoInDistribution (fun (n : ℕ) w ↦ report ((n : ℝ) * Threshold.sampleMin s n w)
      (depth M n w) 0 (offset e s M n w)) atTop
        (fun q : ℝ × ℝ ↦ limit 0 (q.1,q.2,0)) (fun _ ↦ P)
        ((expMeasure a⁻¹).prod (gaussianReal 0 (1 / heldChordInformation a 1 a).toNNReal)) ∧
    Tendsto (fun n ↦ P {w | (M.estimate n w).2.2 = -1}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | (chart (M.estimate n w)).1 = e - Threshold.sampleMin s n w})
      atTop (𝓝 (1 / 2)) := by
  let := isProbabilityMeasure_expMeasure (inv_pos.mpr ha)
  have h : Approximates P (step s) (fun _ _ ↦ 0) (depth M) (offset e s M) (fun _ _ ↦ 0) 0 := by
    intro δ hδ
    filter_upwards [balance ha (held ha) s M hf hδ, hg δ hδ] with nw hb hU
    refine ⟨hb.1,hb.2.1,⟨_,hU.1,hU.2,le_rfl⟩,hb.2.2,?_⟩
    have ht := hb.1
    simp only [zero_mul, add_zero, sub_zero, abs_zero]
    exact mul_nonneg hδ.le (add_nonneg zero_le_one ht)
  exact limit_of_profile ha s M (heldChordInformation_pos_one_le ha le_rfl a) (joint_score ha s) h

end Asymptotics.Endpoint.GEV.UnitScale

end
