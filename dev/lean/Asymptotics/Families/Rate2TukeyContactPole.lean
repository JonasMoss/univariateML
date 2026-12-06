module
public import Asymptotics.Families.TukeyHeldScaleScore
import all Asymptotics.Families.TukeyHeldScaleSelection
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Rate2TukeyContactPole
open TukeyLambdaRegular

/-- For the U-shaped jump branch the location score has a genuine
pole at contact, of order u^(lambda-2) in quantile coordinates.
Thus the bounded-variation score proof for lambda>2 cannot simply
be applied to this branch. -/
theorem left_score_pole {l : ℝ} (hl : 1<l) (h2 : l<2) :
    Tendsto (fun u : ℝ ↦ u^(2-l)*(-jumpLogSlope l u)) (𝓝[>] 0) (𝓝 (l-1)) := by
  have hp : Tendsto (fun u : ℝ ↦ u^(2-l)) (𝓝[>] 0) (𝓝 0) := by
    have h : Tendsto (fun u : ℝ ↦ u^(2-l)) (𝓝 0) (𝓝 ((0:ℝ)^(2-l))) :=
      (continuous_rpow_const (by linarith : 0≤2-l)).continuousAt.tendsto
    rw [zero_rpow (by linarith : 2-l≠0)] at h
    exact h.mono_left nhdsWithin_le_nhds
  have hq : Tendsto (fun u : ℝ ↦ (1-u)^(l-2)) (𝓝[>] 0) (𝓝 1) := by
    have h : ContinuousAt (fun u : ℝ ↦ (1-u)^(l-2)) 0 := by
      apply ContinuousAt.rpow_const
      · fun_prop
      · left; norm_num
    simpa using h.tendsto.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds)
  have hu : Tendsto (fun u : ℝ ↦ u^(l-1)) (𝓝[>] 0) (𝓝 0) := by
    have h : Tendsto (fun u : ℝ ↦ u^(l-1)) (𝓝 0) (𝓝 ((0:ℝ)^(l-1))) :=
      (continuous_rpow_const (by linarith : 0≤l-1)).continuousAt.tendsto
    rw [zero_rpow (by linarith : l-1≠0)] at h
    exact h.mono_left nhdsWithin_le_nhds
  have hv : Tendsto (fun u : ℝ ↦ (1-u)^(l-1)) (𝓝[>] 0) (𝓝 1) := by
    have h : ContinuousAt (fun u : ℝ ↦ (1-u)^(l-1)) 0 := by
      apply ContinuousAt.rpow_const
      · fun_prop
      · left; norm_num
    simpa using h.tendsto.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds)
  have hd : Tendsto (jumpWeightDenom l) (𝓝[>] 0) (𝓝 1) := by
    change Tendsto (fun u : ℝ ↦ u^(l-1)+(1-u)^(l-1)) (𝓝[>] 0) (𝓝 1)
    simpa using hu.add hv
  have h := ((tendsto_const_nhds (x:=(l-1))).mul
    ((tendsto_const_nhds (x:=(1:ℝ))).sub (hp.mul hq))).div (hd.pow 2) (by norm_num)
  simp only [zero_mul,sub_zero,mul_one,one_pow,div_one] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with u hu
  have hu0 : 0<u := hu
  change (l-1)*(1-u^(2-l)*(1-u)^(l-2))/(jumpWeightDenom l u)^2 =
      u^(2-l)*(-jumpLogSlope l u)
  unfold jumpLogSlope jumpWeightSlope
  have he : u^(2-l)*u^(l-2)=1 := by rw [←rpow_add hu0,show 2-l+(l-2)=0 by ring,rpow_zero]
  rw [neg_div,neg_neg,←mul_div_assoc]
  congr 1
  calc
    (l-1)*(1-u^(2-l)*(1-u)^(l-2)) =
      (l-1)*(u^(2-l)*u^(l-2)-u^(2-l)*(1-u)^(l-2)) := by rw [he]
    _ = _ := by ring

theorem left_score_diverges {l : ℝ} (hl : 1<l) (h2 : l<2) :
    Tendsto (fun u : ℝ ↦ -jumpLogSlope l u) (𝓝[>] 0) atTop := by
  have h := Filter.Tendsto.pos_mul_atTop (sub_pos.mpr hl) (left_score_pole hl h2)
    (tendsto_rpow_neg_nhdsGT_zero (by linarith : l-2<0))
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin] with u hu
  have hu' : 0<u := hu
  have he : u^(2-l)*u^(l-2)=1 := by
    rw [←rpow_add hu',show 2-l+(l-2)=0 by ring,rpow_zero]
  calc
    u^(2-l)*(-jumpLogSlope l u)*u^(l-2) =
      (u^(2-l)*u^(l-2))*(-jumpLogSlope l u) := by ring
    _ = _ := by rw [he,one_mul]

#print axioms left_score_diverges
#print axioms left_score_pole
end Asymptotics.Rate2TukeyContactPole
