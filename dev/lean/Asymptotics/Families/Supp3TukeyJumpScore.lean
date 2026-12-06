module
public import Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyHeldScaleSelection

import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Supp3TukeyJumpScore
open TukeyLambdaRegular

/-- At a U-shaped jump edge the standardized log-density derivative
diverges with exponent lambda-2. The coefficient is signed, not the
inverse-distance pole of the subuniform family. -/
theorem left_score_edge {l : ℝ} (hl : 1<l) (h2 : l<2) :
    Tendsto (fun u : ℝ ↦ u^(2-l)*jumpLogSlope l u) (𝓝[>] 0) (𝓝 (-(l-1))) := by
  have hD : Tendsto (jumpWeightDenom l) (𝓝[>] 0) (𝓝 1) := by
    have hC : Continuous (jumpWeightDenom l) :=
      (continuous_rpow_const (by linarith : 0≤l-1)).add
        ((continuous_rpow_const (by linarith : 0≤l-1)).comp (continuous_const.sub continuous_id))
    have h := hC.continuousAt (x:=0) |>.continuousWithinAt (s:=Ioi 0)
    change Tendsto (jumpWeightDenom l) (𝓝[>] 0) (𝓝 (jumpWeightDenom l 0)) at h
    simpa [jumpWeightDenom,zero_rpow (show l-1≠0 by linarith)] using h
  have hA : Tendsto (fun u : ℝ ↦ u^(2-l)) (𝓝[>] 0) (𝓝 0) := by
    have h := (continuous_rpow_const (by linarith : 0≤2-l)).continuousAt (x:=0) |>.continuousWithinAt (s:=Ioi 0)
    change Tendsto (fun u : ℝ ↦ u^(2-l)) (𝓝[>] 0) (𝓝 ((0:ℝ)^(2-l))) at h
    simpa [zero_rpow (show 2-l≠0 by linarith)] using h
  have hB : Tendsto (fun u : ℝ ↦ (1-u)^(l-2)) (𝓝[>] 0) (𝓝 1) := by
    have ha : Tendsto (fun u : ℝ ↦ 1-u) (𝓝[>] 0) (𝓝 1) := by
      have hh := (show ContinuousAt (fun u : ℝ ↦ 1-u) 0 by fun_prop).continuousWithinAt (s:=Ioi 0)
      change Tendsto (fun u : ℝ ↦ 1-u) (𝓝[>] 0) (𝓝 (1-0)) at hh
      simpa using hh
    have hh := (continuousAt_rpow_const 1 (l-2) (Or.inl one_ne_zero)).tendsto.comp ha
    simpa [Function.comp_def] using hh
  have h := ((hA.mul hB).const_sub 1).const_mul (-(l-1))
  have h' := h.div (hD.pow 2) (by norm_num : (1:ℝ)^2≠0)
  simp only [zero_mul,sub_zero,mul_one,one_pow,div_one] at h'
  apply h'.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with u hu
  have hu' : 0<u := hu
  change -(l-1)*(1-u^(2-l)*(1-u)^(l-2))/(jumpWeightDenom l u)^2=_
  unfold jumpLogSlope jumpWeightSlope
  rw [←mul_div_assoc]
  congr 1
  have hpow : u^(2-l)*u^(l-2)=1 := by
    rw [←rpow_add hu',show 2-l+(l-2)=0 by ring,rpow_zero]
  linear_combination (l-1)*hpow

/-- In the lower part of the U-shaped jump regime the truth score
is not square integrable, even in the uniform quantile coordinate.
Thus a root-n Gaussian sign argument cannot cover this entire row. -/
theorem jump_score_infinite_second_moment {l : ℝ} (hl : 1<l) (hcrit : l≤3/2) :
    ¬ IntegrableOn (fun u : ℝ ↦ (jumpLogSlope l u)^2) (Ioo 0 1) := by
  intro hi
  let c := (l-1)/2
  have hc : 0<c := by dsimp [c]; linarith
  have h := (left_score_edge hl (by linarith)).abs
  rw [abs_of_neg (by linarith : -(l-1)<0)] at h
  have he : ∀ᶠ u : ℝ in 𝓝[>] 0, c < |u^(2-l)*jumpLogSlope l u| :=
    h.eventually (Ioi_mem_nhds (by dsimp [c]; linarith))
  obtain ⟨δ,hδ,hb⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp he
  let d := min δ 1
  have hd : 0<d := lt_min hδ one_pos
  have hI : IntegrableOn (fun u : ℝ ↦ (jumpLogSlope l u)^2) (Ioo 0 d) :=
    hi.mono_set (Ioo_subset_Ioo_right (min_le_right _ _))
  have hD (u : ℝ) (hu : u∈Ioo 0 d) : u^(2*(l-2))≤c⁻¹^2*(jumpLogSlope l u)^2 := by
    have h' := hb (show u∈Ioo 0 δ from ⟨hu.1,hu.2.trans_le (min_le_left _ _)⟩)
    change c < |u^(2-l)*jumpLogSlope l u| at h'
    rw [abs_mul,abs_of_nonneg (rpow_nonneg hu.1.le _)] at h'
    have hL : c*u^(l-2)≤|jumpLogSlope l u| := by
      have hP : c/u^(2-l)≤|jumpLogSlope l u| := by
        apply (div_le_iff₀ (rpow_pos_of_pos hu.1 (2-l))).2
        rw [mul_comm]
        exact h'.le
      rwa [div_eq_mul_inv,←rpow_neg hu.1.le,show -(2-l)=l-2 by ring] at hP
    have hSq := pow_le_pow_left₀ (mul_nonneg hc.le (rpow_nonneg hu.1.le _)) hL 2
    rw [mul_pow,←rpow_natCast (u^(l-2)) 2,←rpow_mul hu.1.le,sq_abs] at hSq
    have hmul : (l-2)*(↑(2:ℕ):ℝ)=2*(l-2) := by push_cast; ring
    rw [hmul] at hSq
    apply (le_of_mul_le_mul_left _ (sq_pos_of_pos hc))
    have he : c^2*(c⁻¹^2*(jumpLogSlope l u)^2)=(jumpLogSlope l u)^2 := by field_simp [hc.ne']
    rw [he]
    exact hSq
  have hp : IntegrableOn (fun u : ℝ ↦ u^(2*(l-2))) (Ioo 0 d) := by
    apply (hI.const_mul (c⁻¹^2)).mono'
      (show AEStronglyMeasurable (fun u : ℝ ↦ u^(2*(l-2))) _ from (show Measurable _ by fun_prop).aestronglyMeasurable)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    rw [Real.norm_of_nonneg (rpow_nonneg hu.1.le _)]
    exact hD u hu
  have hpow := (intervalIntegral.integrableOn_Ioo_rpow_iff hd).1 hp
  linarith

#print axioms jump_score_infinite_second_moment
#print axioms left_score_edge
end Asymptotics.Supp3TukeyJumpScore
