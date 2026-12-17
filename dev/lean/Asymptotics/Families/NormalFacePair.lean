module

public import Asymptotics.Families.EMGNormalDecision
public import Asymptotics.Families.BhattNormalDecision
public import Asymptotics.Families.NormalFaceLimit
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence

set_option linter.style.header false

/-! # Simultaneous normal decisions for the same observations

The cubic and quartic scores are orthogonal under the standard normal.
Their Gaussian limits are independent. The two exact likelihood decisions
therefore give four equally likely combinations in the limit.

## Deviations

A normal win means strict dominance over every positive-width alternative.
The Bhattacharjee mean may be held or fitted. The comparison concerns the
two separate fits, without optimizing over the union of the families.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Set Real
open scoped ENNReal

namespace Asymptotics.NormalFacePair
open NormalFaceFit EMGNormalMoments

private def side (yes : Bool) : Set ℝ := if yes then Iic 0 else (Iic 0)ᶜ

private theorem side_meas (yes : Bool) : MeasurableSet (side yes) := by
  cases yes
  · exact measurableSet_Iic.compl
  · exact measurableSet_Iic

private theorem half (i : Fin 4) (yes : Bool) :
    law ((fun v : V => v i) ⁻¹' side yes) = 1 / 2 := by
  have hv : 0 < information i i := scoreMoments.posDef.diag_pos
  rw [← Measure.map_apply (by fun_prop) (side_meas yes), (coordinate i).map_eq]
  have h := Face.gaussian_half_nonpositive _ (Real.toNNReal_pos.mpr hv).ne'
  cases yes
  · rw [show side false = (Iic 0)ᶜ by rfl, prob_compl_eq_one_sub measurableSet_Iic,
      h, ENNReal.sub_half ENNReal.one_ne_top]
  · exact h

private theorem null (i : Fin 4) (yes : Bool) :
    law (frontier ((fun v : V => v i) ⁻¹' side yes)) = 0 := by
  have hs : frontier (side yes) ⊆ {0} := by
    cases yes <;> simp only [side, Bool.false_eq_true, ite_false, ite_true, frontier_compl]
      <;> exact frontier_Iic_subset 0
  apply measure_mono_null ((show Continuous (fun v : V => v i) by fun_prop).frontier_preimage_subset
    (side yes) |>.trans (preimage_mono hs))
  change law {v | v i = 0} = 0
  simpa using ae_iff.mp (coordinate_ne_zero i)

private def quadrant (e h : Bool) : Set V :=
  ((fun v : V => v 2) ⁻¹' side e) ∩ ((fun v : V => v 3) ⁻¹' side h)

private theorem mass (e h : Bool) : law (quadrant e h) = 1 / 4 := by
  have hg : HasGaussianLaw (fun v : V => (v 2, v 3)) law := by
    unfold law
    apply IsGaussian.hasGaussianLaw_id.map_of_measurable
      ((EuclideanSpace.proj 2).prod (EuclideanSpace.proj 3))
    fun_prop
  have hc := covariance_eval_multivariateGaussian (μ := (0 : V))
    scoreMoments.posDef.posSemidef 2 3
  have hi := hg.indepFun_of_covariance_eq_zero (by simpa [information, law] using hc)
  unfold quadrant
  rw [hi.measure_inter_preimage_eq_mul _ _ (side_meas e) (side_meas h), half, half]
  apply (ENNReal.toReal_eq_toReal_iff' (by finiteness) (by finiteness)).mp
  norm_num [ENNReal.toReal_div]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

private theorem score_probability (s : IIDSample P N) (e h : Bool) :
    Tendsto (fun n => P (normalizedScore s score n ⁻¹' quadrant e h)) atTop (𝓝 (1 / 4)) := by
  have hf : law.map id (frontier (quadrant e h)) = 0 := by
    rw [Measure.map_id]
    refine measure_mono_null (frontier_inter_subset _ _) (measure_union_null ?_ ?_)
    · exact measure_mono_null inter_subset_left (null 2 e)
    · exact measure_mono_null inter_subset_right (null 3 h)
  have hm : MeasurableSet (quadrant e h) :=
    ((side_meas e).preimage (by fun_prop)).inter ((side_meas h).preimage (by fun_prop))
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' (joint s).tendsto hf
  change Tendsto (fun n => P.map (normalizedScore s score n) (quadrant e h)) atTop
    (𝓝 (law.map id (quadrant e h))) at ht
  rw [Measure.map_id, mass] at ht
  exact ht.congr' (.of_forall fun n =>
    Measure.map_apply_of_aemeasurable ((joint s).forall_aemeasurable n) hm)

private theorem side_iff (yes : Bool) {D : Prop} {z : ℝ} (hd : D ↔ z ≤ 0) :
    (D ↔ yes = true) ↔ z ∈ side yes := by
  cases yes <;> simp [hd,side]

/-- Fit both models to the same observations. Each Boolean says whether
the fitted normal should win its comparison. -/
theorem probability (s : IIDSample P N) (held emgNormal bhattNormal : Bool) :
    Tendsto (fun n => P {ω | let x := data s n ω;
      (Wins x (first x) (EMGNormalDecision.values x) ↔ emgNormal = true) ∧
      (Wins x (BhattNormalDecision.center held x) (BhattNormalDecision.values held x) ↔
        bhattNormal = true)}) atTop (𝓝 (1 / 4)) := by
  let G (n : ℕ) := {ω | let x := data s n ω;
    Decision x (first x) (EMGNormalDecision.values x) (√(n : ℝ) * EMGNormalSample.score x) ∧
    Decision x (BhattNormalDecision.center held x) (BhattNormalDecision.values held x)
      (√(n : ℝ) * BhattMatchedEight.empirical x)}
  have hgood : Tendsto (fun n => P (G n)ᶜ) atTop (𝓝 0) := by
    have ha := (EMGNormalDecision.agreement s).add (BhattNormalDecision.agreement s held)
    rw [add_zero] at ha
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ha
    · exact .of_forall fun _ => bot_le
    refine .of_forall fun n => le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hw
    exact not_and_or.mp hw
  refine SelectionPriority.transfer hgood ?_ (score_probability s emgNormal bhattNormal)
  intro n ω hw
  have hu := side_iff emgNormal hw.1.iff
  have hv := side_iff bhattNormal hw.2.iff
  simp only [mem_preimage, quadrant, mem_inter_iff, at_coordinate]
  exact and_congr hu hv

end Asymptotics.NormalFacePair
