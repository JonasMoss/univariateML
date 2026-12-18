module

public import Asymptotics.Families.TukeyAliasScore
public import Asymptotics.Face.ExactSelection

set_option linter.style.header false

/-!
# One-sided shape selection by comparing two likelihood values

## Deviations

This is a reduction. The upper bound is required only at the fitted
point. The lower bound can be witnessed by any feasible trial.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def peak (z : ℝ) := max z 0 / information

def height (z : ℝ) := (max z 0)^2 / information

/-- v is the nonnegative scaled departure from shape one, d is twice
the gain over the best uniform fit, z the inward score and e an error. -/
structure Comparison (z e v d : ℝ) : Prop where
  feasible : 0 ≤ v
  uniform : 0 ≤ d
  trial : height z - e ≤ d
  upper : d ≤ 2 * (z + e) * v - (information - e) * v^2

theorem Comparison.zero {z e v d : ℝ} (h : Comparison z e v d)
    (he : e < information) (hz : z + e < 0) : v = 0 := by
  by_contra hv
  have hp := lt_of_le_of_ne h.feasible (Ne.symm hv)
  have hh := mul_neg_of_neg_of_pos hz hp
  have hq := mul_nonneg (sub_nonneg.mpr he.le) (sq_nonneg v)
  linarith only [h.uniform, h.upper, hh, hq]

theorem Comparison.nonzero {z e v d : ℝ} (h : Comparison z e v d)
    (hz : e < height z) : 0 < v := by
  refine lt_of_le_of_ne h.feasible ?_
  intro hv
  have ht := h.upper
  rw [← hv] at ht
  linarith [h.trial]

private theorem Comparison.bound {z e v d : ℝ} (h : Comparison z e v d)
    (he : e < information) :
    let C := information - e
    let Z := max (z + e) 0
    d + C * (v - Z / C)^2 ≤ Z^2 / C := by
  intro C Z
  have hc : 0 < C := sub_pos.mpr he
  have hz : 2 * (z + e) * v ≤ 2 * Z * v :=
    mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left (le_max_left _ _) (by norm_num))
      h.feasible
  have hh : d ≤ 2 * Z * v - C * v^2 := h.upper.trans (sub_le_sub_right hz _)
  calc
    _ ≤ (2 * Z * v - C * v^2) + C * (v - Z / C)^2 := by gcongr
    _ = _ := by field_simp; ring

theorem shape_gain {z e v d : ℕ → ℝ} {a : ℝ}
    (hz : Tendsto z atTop (𝓝 a)) (he : Tendsto e atTop (𝓝 0))
    (hc : ∀ᶠ j in atTop, Comparison (z j) (e j) (v j) (d j)) :
    Tendsto v atTop (𝓝 (peak a)) ∧ Tendsto d atTop (𝓝 (height a)) := by
  let C (j : ℕ) := information - e j
  let Z (j : ℕ) := max (z j + e j) 0
  have hC : Tendsto C atTop (𝓝 information) := by
    simpa [C] using (tendsto_const_nhds (x := information)).sub he
  have hZ : Tendsto Z atTop (𝓝 (max a 0)) := by
    simpa [Z] using (hz.add he).max (tendsto_const_nhds (x := (0:ℝ)))
  have hw := hZ.div hC info_pos.ne'
  have hu := (hZ.pow 2).div hC info_pos.ne'
  have hl : Tendsto (fun j ↦ height (z j) - e j) atTop (𝓝 (height a)) := by
    simpa [height] using (((hz.max (tendsto_const_nhds (x := (0:ℝ)))).pow 2).div_const
      information).sub he
  have hp := he.eventually (gt_mem_nhds info_pos)
  have hd : Tendsto d atTop (𝓝 (height a)) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hu (hc.mono fun _ h ↦ h.trial) ?_
    filter_upwards [hc, hp] with j h hj
    exact (le_add_of_nonneg_right (mul_nonneg (sub_nonneg.mpr hj.le) (sq_nonneg _))).trans
      (h.bound hj)
  have hs : Tendsto (fun j ↦ (v j - Z j / C j)^2) atTop (𝓝 0) := by
    have ht := (hu.sub hd).div hC info_pos.ne'
    unfold height at ht
    rw [sub_self, zero_div] at ht
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ sq_nonneg _) ?_
    filter_upwards [hc, hp] with j h hj
    apply (le_div_iff₀ (sub_pos.mpr hj)).mpr
    rw [mul_comm, le_sub_iff_add_le, add_comm]
    exact h.bound hj
  have ha := hs.sqrt
  simp only [sqrt_sq_eq_abs, sqrt_zero] at ha
  have hn : Tendsto (fun j ↦ v j - Z j / C j) atTop (𝓝 0) :=
    tendsto_zero_iff_norm_tendsto_zero.mpr (by simpa only [Real.norm_eq_abs] using ha)
  exact ⟨by simpa only [peak, Pi.div_apply, sub_add_cancel, zero_add] using hn.add hw, hd⟩

/-- Exact branch selection follows already from the two comparisons,
without an endpoint score hypothesis. -/
theorem selection (s : IIDSample P (uniformLaw 0 1)) {v d : ℕ → Ω → ℝ} {e : ℕ → ℝ}
    (he : Tendsto e atTop (𝓝 0))
    (hc : Tendsto (fun n ↦ P {ω | ¬ Comparison (normalizedScore s score n ω)
      (e n) (v n ω) (d n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | v n ω = 0}) atTop (𝓝 (1/2)) := by
  apply Face.ExactSelection.gaussian_probability (Real.toNNReal_pos.mpr info_pos).ne' (clt s)
  apply Face.ExactSelection.sign_bridge (clt s) (measure_singleton _)
  intro ε hε
  let G (n : ℕ) := {ω | Comparison (normalizedScore s score n ω) (e n) (v n ω) (d n ω) ∧
    e n < information ∧ e n < ε ∧ e n < ε^2 / information}
  refine ⟨G, ?_, ?_⟩
  · refine hc.congr' ?_
    filter_upwards [he.eventually (gt_mem_nhds info_pos), he.eventually (gt_mem_nhds hε),
      he.eventually (gt_mem_nhds (div_pos (pow_pos hε 2) info_pos))] with n hi hj hk
    simp [G, hi, hj, hk, compl_ofPred]
  · rintro n ω ⟨h, hi, hj, hk⟩ hz
    change v n ω = 0 ↔ normalizedScore s score n ω ≤ 0
    rcases lt_or_gt_of_ne (abs_pos.mp (hε.trans hz)).symm with h' | h'
    · rw [abs_of_pos h'] at hz
      have hu : e n < height (normalizedScore s score n ω) := by
        rw [height, max_eq_left h'.le]
        exact hk.trans (div_lt_div_of_pos_right (by nlinarith) info_pos)
      exact iff_of_false (h.nonzero hu).ne' h'.not_ge
    · rw [abs_of_neg h'] at hz
      exact iff_of_true (h.zero hi (by linarith)) h'.le

end Asymptotics.TukeyLambdaRegular.Alias
end
end
