module

public import Asymptotics.Families.FKMLContactGapTripleLimit
public import Asymptotics.Families.FKMLContactTripleLeftStep
public import Asymptotics.Families.FKMLPivotInfoRight
import all Asymptotics.Families.FKMLMultiScoreLeft
import all Asymptotics.Families.FKMLPivotInfo
import Mathlib.Tactic

set_option linter.style.header false

/-! # Contact correction for the scale and shape information, issue #142

The tangent uses log scale in the ambient chart. Its left flux is half
the squared scale increment. The change back to physical scale cancels
this term through the nonzero mean of the scale score.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

variable {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2))

def axis (v : V) : ScoreSpace := !₂[v 0,v 0,0,v 1]

theorem axis_inner (t p : ℝ) (v : V) :
    ⟪scoreVector 1 t p,axis v⟫ = ⟪pairScore t p,v⟫ := by
  simp [vector_inner,fullScore,projection,axis,pair_inner,anchoredScore]
  ring

include ht in
theorem flux_left (v : V) :
    Tendsto (flux (trueParam 1 t) (axis v)) (𝓝[>] 0) (𝓝 ((v 0)^2/2)) := by
  obtain ⟨_,hv,ha⟩ := FKMLMixed.slow_terms ht
  have h : Tendsto (fun p : ℝ ↦ 1-p) (𝓝[>] 0) (𝓝 1) := by
    simpa using (show Continuous (fun p : ℝ ↦ 1-p) by fun_prop).continuousAt
      (x:=0) |>.continuousWithinAt (s:=Ioi 0) |>.tendsto
  have hq : Tendsto (quantile 1 t) (𝓝[>] 0) (𝓝 (-1)) := by
    have hc : ContinuousAt (quantile 1 t) 0 := by
      simp only [show quantile 1 t = fun p ↦ tail t (1-p) - (1-p) by ext; simp [quantile,tail]]
      unfold tail
      split <;> fun_prop (disch := norm_num)
    simpa [show quantile 1 t 0 = -1 by simp [quantile,tail]] using
      hc.continuousWithinAt (s:=Ioi 0) |>.tendsto
  have hD : Tendsto (displacement 1 t) (𝓝[>] 0) (𝓝 (-(1+1:ℝ)⁻¹)) := by
    rw [show displacement 1 t = fun p ↦ -(1+(1-p)^(t-1))⁻¹ by ext; simp [displacement]]
    simpa using
      ((tendsto_const_nhds (x:=(1:ℝ))).add (h.rpow_const (p:=t-1) (Or.inl one_ne_zero))).inv₀
        (by norm_num) |>.neg
  have hL : Tendsto (locationScore 1 t) (𝓝[>] 0) (𝓝 ((1-t)/(1+1)^2)) := by
    have hc : ContinuousAt (locationScore 1 t) 0 := by
      simp only [show locationScore 1 t = fun p ↦ contribution t 1 (1-p) by
        ext; simp [locationScore,contribution]]
      unfold contribution
      simp only [sub_self,rpow_zero]
      fun_prop (disch := norm_num)
    simpa [show locationScore 1 t 0 = (1-t)/(1+1)^2 by simp [locationScore,contribution]] using
      hc.continuousWithinAt (s:=Ioi 0) |>.tendsto
  have hW := ((tendsto_const_nhds (x:=v 0)).add (hq.const_mul (v 0))).sub (hv.const_mul (v 1))
  have hA := ((tendsto_const_nhds (x:=-v 0*v 0)).add
    ((hv.const_mul (v 1)).neg.const_mul (v 0))).add (ha.const_mul (v 1 ^ 2)).neg
  have hB := ((hW.mul (h.log one_ne_zero)).mul
    ((h.rpow_const (p:=t-1) (Or.inl one_ne_zero)).mul hD)).const_mul (2*v 1)
  have H := hD.mul (((hA.add hB).add ((hW.pow 2).mul hL)).sub (hW.const_mul (v 0)))
  simp only [mul_zero,log_one,add_zero,mul_neg,mul_one,add_neg_cancel,zero_mul,zero_pow
    (by decide : 2 ≠ 0),sub_zero,neg_zero] at H
  convert H.congr' _ using 2
  · ring
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [FKMLMixed.multi_flux_formula (q:=trueParam 1 t) one_pos hp]
  simp [axis,speed,trueParam]

include ht in
theorem information (v : V) :
    Tendsto (fun d ↦ ⟪centerMean (trueParam 1 t) (core d) (axis v),axis v⟫)
      (𝓝[>] 0) (𝓝 (-(v 0)^2/2 - ∫ p, ⟪pairScore t p,v⟫ ^ 2 ∂unitLaw)) := by
  let J := fun p ↦ ⟪pairScore t p, v⟫ ^ 2
  have hi : Integrable J unitLaw := ((moments ht).square_integrable v).integrable_sq
  have hj : Tendsto (fun d ↦ ∫ p, (core d).indicator J p ∂unitLaw)
      (𝓝[>] 0) (𝓝 (∫ p, J p ∂unitLaw)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun p ↦ ‖J p‖)
      (.of_forall fun d ↦ (hi.indicator measurableSet_Icc).aestronglyMeasurable) ?_ hi.norm ?_
    · filter_upwards [] with d
      filter_upwards [] with p
      exact norm_indicator_le_norm_self _ _
    filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
      ae_restrict_mem measurableSet_Ioo] with p hp
    apply tendsto_const_nhds.congr'
    filter_upwards [Ioo_mem_nhdsGT hp.1, Ioo_mem_nhdsGT (sub_pos.mpr hp.2)] with d hd hd'
    exact (indicator_of_mem (show p ∈ core d from ⟨hd.2.le, by linarith [hd'.2]⟩) J).symm
  have hc : Tendsto (fun d : ℝ ↦ 1 - d) (𝓝[>] 0) (𝓝[<] 1) := by
    rw [tendsto_nhdsWithin_iff]
    constructor
    · simpa using ((show Continuous (fun d : ℝ ↦ 1 - d) by fun_prop).continuousAt
        (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
    filter_upwards [self_mem_nhdsWithin] with d hd using sub_lt_self _ hd
  have h := (((mixed_flux_right_contact (q:=trueParam 1 t) one_pos
    ⟨by norm_num [trueParam],le_rfl⟩ ht (axis v)).comp hc).sub (flux_left ht v)).sub hj
  rw [zero_sub,← neg_div] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT (by norm_num : (0 : ℝ) < 1 / 2)] with d hd
  exact (eq_sub_iff_add_eq.mpr (FKMLMixed.compact_identity (q:=trueParam 1 t)
    one_pos (axis v) J hi (fun p ↦ by simp only [trueParam,axis_inner,J]) hd)).symm

end Asymptotics.FKMLContact.Triple
