module

public import Asymptotics.Families.FKMLContactRegularVectorInfo
public import Asymptotics.Families.FKMLContactVectorStep
public import Asymptotics.Families.FKMLPivotInfoRight
import all Asymptotics.Families.FKMLMultiScoreLeft
import all Asymptotics.Families.FKMLPivotInfoLeft
import all Asymptotics.Families.FKMLPivotInfo
import Mathlib.Tactic

set_option linter.style.header false

/-! # Boundary correction for regular FKML shape and scale information, issue #142

The tangent preserves the left endpoint to first order. Its second
order flux accounts for the curvature of the fixed-endpoint chart.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

variable {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2))

def correction (v : V) := v 0 ^ 2/2 - v 0*v 1 + v 1^2

theorem axis_inner (t p : ℝ) (v : V) :
    ⟪scoreVector 1 t p,axis v⟫ = ⟪scores t p,v⟫ := by
  simp [vector_inner,fullScore,projection,axis,scores_inner,anchoredScore,contactScore]
  ring

private theorem p_log : Tendsto (fun p : ℝ ↦ p*log p) (𝓝[>] 0) (𝓝 0) := by
  simpa [mul_comm] using tendsto_log_mul_rpow_nhdsGT_zero one_pos

private theorem sqrt_log : Tendsto (fun p : ℝ ↦ √p*log p) (𝓝[>] 0) (𝓝 0) := by
  simpa [mul_comm,sqrt_eq_rpow] using tendsto_log_mul_rpow_nhdsGT_zero (by norm_num : (0:ℝ)<1/2)

private theorem p_log_sq : Tendsto (fun p : ℝ ↦ p*log p^2) (𝓝[>] 0) (𝓝 0) := by
  have h := sqrt_log.pow 2
  rw [zero_pow (by decide : 2 ≠ 0)] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [mul_pow,sq_sqrt hp.1.le]

private theorem acceleration_limit : Tendsto (acceleration 1) (𝓝[>] 0) (𝓝 (-2)) := by
  have hi : Tendsto (fun p : ℝ ↦ p) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have h := (((p_log_sq.const_add (-2)).sub (p_log.const_mul 2)).add (hi.const_mul 2))
  simp only [mul_zero,add_zero,sub_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [FKMLMixed.fast_acceleration one_pos hp]
  simp only [rpow_one,one_pow,div_one]
  ring

include ht in
private theorem speed_log (v : V) :
    Tendsto (fun p ↦ speed 1 t p (axis v)*log p) (𝓝[>] 0) (𝓝 0) := by
  have hu {f : ℝ → ℝ} (hf : Tendsto (fun p ↦ f p / √p) (𝓝[>] 0) (𝓝 0)) :
      Tendsto (fun p ↦ f p * log p) (𝓝[>] 0) (𝓝 0) := by
    have h := hf.mul sqrt_log
    rw [mul_zero] at h
    apply h.congr'
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    rw [← mul_assoc,div_mul_cancel₀ _ (sqrt_pos.mpr hp.1).ne']
  have ho := hu (f:=fun p ↦ tail t (1-p)) (FKMLMixed.opposite_sqrt ht)
  have hv := hu (f:=fun p ↦ velocity t (1-p)) (FKMLMixed.slow_terms ht).1
  have h := (((p_log.add ho).const_mul (v 0)).add
    ((p_log_sq.sub p_log).const_mul (v 1))).sub (hv.const_mul (v 2))
  simp only [mul_zero,add_zero,sub_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  simp [speed,axis,quantile,show tail 1 p = 1-p by simp [tail],
    FKMLMixed.fast_velocity one_pos hp]
  ring

include ht in
theorem flux_left (v : V) :
    Tendsto (flux (trueParam 1 t) (axis v)) (𝓝[>] 0) (𝓝 (correction v)) := by
  obtain ⟨_,hv,ha⟩ := FKMLMixed.slow_terms ht
  have h : Tendsto (fun p : ℝ ↦ 1-p) (𝓝[>] 0) (𝓝 1) := by
    simpa using (show Continuous (fun p : ℝ ↦ 1-p) by fun_prop).continuousAt
      (x:=0) |>.continuousWithinAt (s:=Ioi 0) |>.tendsto
  have hD := ((displacement_cont t).continuousWithinAt (s:=Ioi 0)).tendsto
  have hL := ((location_cont t).continuousWithinAt (s:=Ioi 0)).tendsto
  have hW : Tendsto (fun p ↦ speed 1 t p (axis v)) (𝓝[>] 0) (𝓝 0) := by
    have h' := (speed_log ht v).mul tendsto_log_nhdsGT_zero.inv_tendsto_atBot
    rw [mul_zero] at h'
    apply h'.congr'
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    exact mul_inv_cancel_right₀ (log_neg hp.1 hp.2).ne _
  have hv' : Tendsto (velocity 1) (𝓝[>] 0) (𝓝 1) := by
    simpa using velocity_near_zero.add_const 1
  have hA := (((hv'.const_mul (v 1)).sub (hv.const_mul (v 2))).const_mul
    (v 0)).const_add (-v 0*(v 0-v 1))
  have hB := (acceleration_limit.const_mul (v 1 ^ 2)).sub (ha.const_mul (v 2 ^ 2))
  have hC := ((speed_log ht v).mul hD).const_mul (2*v 1)
  have hE := ((hW.mul (h.log one_ne_zero)).mul
    ((h.rpow_const (p:=t-1) (Or.inl one_ne_zero)).mul hD)).const_mul (2*v 2)
  have H := hD.mul (((((hA.add hB).add hC).add hE).add ((hW.pow 2).mul hL)).sub (hW.const_mul (v 0)))
  simp only [mul_zero,add_zero,sub_zero,zero_mul,zero_pow (by decide : 2 ≠ 0)] at H
  convert H.congr' _ using 2
  · simp [correction,displacement]; ring
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  rw [FKMLMixed.multi_flux_formula (q:=trueParam 1 t) one_pos hp]
  simp [axis,trueParam]
include ht in
theorem information (v : V) :
    Tendsto (fun d ↦ ⟪centerMean (trueParam 1 t) (core d) (axis v),axis v⟫)
      (𝓝[>] 0) (𝓝 (-correction v - ∫ p, ⟪scores t p,v⟫ ^ 2 ∂unitLaw)) := by
  let J := fun p ↦ ⟪scores t p, v⟫ ^ 2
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
  rw [zero_sub] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsGT (by norm_num : (0 : ℝ) < 1 / 2)] with d hd
  exact (eq_sub_iff_add_eq.mpr (FKMLMixed.compact_identity (q:=trueParam 1 t)
    one_pos (axis v) J hi (fun p ↦ by simp only [trueParam,axis_inner,J]) hd)).symm

end Asymptotics.FKMLContact.Vector
