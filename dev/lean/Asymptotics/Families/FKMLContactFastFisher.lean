module

public import Asymptotics.Families.FKMLContactFastScoreMoments
public import Asymptotics.Families.FKMLContactFastDistance
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fisher identity for motion of the probability at fixed endpoints

Issue #142. Differentiate the product of the score and probability flux.
The logarithmic growth of the score allows the lower endpoint term to
vanish even when the shape equals one half.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Fast

variable {t p : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
include ht

private theorem speed_bound (hp : p ∈ Ioo (0:ℝ) 1) :
    |-Gb t (log p)/Gx t (log p)| ≤ 3*(|log p|+2) := by
  have ht' : t ∈ Icc (1/3:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have hg := Gx_lower ht' (log p)
  rw [abs_div,abs_neg,abs_of_pos (by linarith : 0 < Gx t (log p)),
    div_le_iff₀ (by linarith)]
  exact (Gb_bound ht' (log_nonpos hp.1.le hp.2.le)).trans
    (by nlinarith [mul_le_mul_of_nonneg_left hg (abs_nonneg (log p))])

theorem cross_integrable :
    Integrable (fun p ↦ Jx t (log p)*(-Gb t (log p)/Gx t (log p))) unitLaw := by
  have ht' : t ∈ Icc (1/3:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨C,hC,h⟩ := J_bounds
  have hc : ContinuousOn (fun p ↦ Jx t (log p)*(-Gb t (log p)/Gx t (log p))) (Ioo (0:ℝ) 1) := by
    intro p hp
    have hf : ContinuousAt (fun p ↦ (t,log p)) p :=
      continuousAt_const.prodMk (continuousAt_log hp.1.ne')
    have hg := Gx_lower ht' (log p)
    exact (((Jx_continuous (q:=(t,log p)) ht0).comp (f:=fun p ↦ (t,log p)) hf).mul
      (((Gb_continuous (q:=(t,log p)) ht0).comp (f:=fun p ↦ (t,log p)) hf).neg.div
        ((Gx_continuous (q:=(t,log p)) ht0).comp (f:=fun p ↦ (t,log p)) hf)
        (by change Gx t (log p) ≠ 0;linarith))).continuousWithinAt
  have hi := ((((FKMLJoint.log_memLp.integrable (by norm_num)).abs.add
    (integrable_const (2:ℝ))).const_mul 3).const_mul C)
  apply hi.mono' (hc.aestronglyMeasurable measurableSet_Ioo)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  rw [norm_eq_abs,abs_mul]
  exact mul_le_mul (h t ht' _ (log_nonpos hp.1.le hp.2.le)).1 (speed_bound ht hp)
    (abs_nonneg _) hC.le

private theorem left_limit :
    Tendsto (fun p ↦ J t (log p)*FKMLJoint.flux t 1 p) (𝓝[>] 0) (𝓝 0) := by
  have ht' : t ∈ Icc (1/3:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨C,hC,h⟩ := J_bounds
  have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hl := (tendsto_log_mul_rpow_nhdsGT_zero (show (0:ℝ) < 1/2 by norm_num)).abs
  have hs := hx.sqrt
  have hu := ((hs.const_mul |J t 0|).add (hl.const_mul C)).mul
    ((hl.add (hs.const_mul 2)).const_mul 3)
  norm_num at hu
  apply squeeze_zero_norm' _ hu
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have hlp := log_nonpos hp.1.le hp.2.le
  obtain ⟨y,hy,he⟩ := segment (a:=0) (b:=log p) (fun y _ ↦ has_Jx ht0 y)
  rw [uIcc_of_ge hlp] at hy
  have hJ : |J t (log p)| ≤ |J t 0| + C*|log p| := by
    rw [sub_zero] at he
    have hh := congrArg abs he
    rw [abs_mul] at hh
    linarith [abs_sub_le (J t (log p)) (J t 0) 0,
      mul_le_mul_of_nonneg_right (h t ht' y hy.2).1 (abs_nonneg (log p)),
      show |J t (log p)-0| = |J t (log p)| by simp,show |J t 0-0| = |J t 0| by simp]
  rw [norm_eq_abs,flux_eq ht0 hp.1,abs_mul,abs_mul,abs_of_pos hp.1,← sqrt_eq_rpow,
    abs_of_nonneg (sqrt_nonneg _)]
  refine (mul_le_mul hJ (mul_le_mul_of_nonneg_left (speed_bound ht hp) hp.1.le)
    (mul_nonneg hp.1.le (abs_nonneg _)) (by positivity)).trans ?_
  exact le_of_eq (by
    linear_combination -3*(|J t 0| + C*|log p|)*(|log p|+2)*Real.sq_sqrt hp.1.le)

private theorem right_limit :
    Tendsto (fun p ↦ J t (log p)*FKMLJoint.flux t 1 p) (𝓝[<] 1) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[<] 1) (𝓝 1) := nhdsWithin_le_nhds
  have hl := hx.log one_ne_zero
  have hp := (tendsto_const_nhds (x:=t)).prodMk_nhds hl
  have hx' := (Gx_continuous (q:=(t,log 1)) ht0).tendsto.comp hp
  have hb' := (Gb_continuous (q:=(t,log 1)) ht0).tendsto.comp hp
  have hj := (has_Jx ht0 (log 1)).continuousAt.tendsto.comp hl
  have hG : Gx t (log 1) ≠ 0 :=
    ne_of_gt ((by norm_num : (0:ℝ)<1/3).trans_le
      (Gx_lower ⟨by linarith [ht.1],ht.2.le⟩ _))
  have h := hj.mul (hx.mul (hb'.neg.div hx' hG))
  have hz : Gb t (log 1) = 0 := by simp [Gb]
  simp only [Function.comp_def,hz,neg_zero,zero_div,mul_zero] at h
  apply h.congr'
  filter_upwards [Ioo_mem_nhdsLT zero_lt_one] with p hp
  rw [flux_eq ht0 hp.1]
  rfl

theorem cross_mean :
    (∫ p, Jx t (log p)*(-Gb t (log p)/Gx t (log p)) ∂unitLaw) =
      -(∫ p, J t (log p)^2 ∂unitLaw) := by
  have ht0 : 0 < t := by linarith [ht.1]
  let f := fun p ↦ J t (log p)*FKMLJoint.flux t 1 p
  let g := fun p ↦ Jx t (log p)*(-Gb t (log p)/Gx t (log p)) + J t (log p)^2
  have hd (p : ℝ) (hp : p ∈ Ioo (0:ℝ) 1) : HasDerivAt f (g p) p := by
    have h := ((has_Jx ht0 (log p)).comp p (hasDerivAt_log hp.1.ne')).mul
      (FKMLJoint.flux_deriv ht0 one_pos hp)
    rw [component_eq t ⟨hp.1,hp.2.le⟩,flux_eq ht0 hp.1] at h
    convert h using 1
    · rfl
    unfold g
    simp only [Function.comp_apply]
    have := hp.1
    field_simp
  have hi := cross_integrable ht
  have hj := (J_memLp ht).integrable_sq
  have hg : IntervalIntegrable g volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact hi.add hj
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one hd hg
    (left_limit ht) (right_limit ht)
  rw [intervalIntegral.integral_of_le zero_le_one,integral_Ioc_eq_integral_Ioo,sub_zero] at h
  change (∫ p, g p ∂unitLaw) = 0 at h
  unfold g at h
  rw [integral_add hi hj] at h
  exact eq_neg_of_add_eq_zero_left h

end Asymptotics.FKMLContact.Fast
