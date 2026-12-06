module
public import Asymptotics.Families.LeftLayerRace
public import Asymptotics.Families.LeftEWExpQuotient
import Mathlib.Analysis.Calculus.Monotone
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftLayerKernel
open ExpWeibullInverseFace LeftEWExpQuotient

/-- Kernel for a one-sided exponential race layer: the finite correction
has coefficient r*ell/n. The derivative at zero identifies width from
distant arrivals. All assumptions are checked separately for each kernel. -/
class LayerKernel where
  loss : ℝ→ℝ
  err : ℝ→ℝ
  slope : ℝ→ℝ
  loss_continuous : Continuous loss
  err_continuous : Continuous err
  loss_norm : ∀ u≥0,‖loss u‖≤u
  err_norm : ∀ u≥0,‖err u‖≤u
  loss_nonneg : ∀ {u : ℝ},0≤u → 0≤loss u
  slope_continuous : Continuous slope
  slope_zero_pos : 0<slope 0
  slope_pos : ∀ {u : ℝ},0<u → 0<slope u
  loss_deriv : ∀ {u : ℝ},0<u → HasDerivAt loss (slope u) u

noncomputable def ew_err (u : ℝ) := if 0<u then ExpWeibullLayer.error u else 0
noncomputable def ew_loss (u : ℝ) := max u 0+ew_err u

theorem ew_err_bounds (u : ℝ) (hu : 0≤u) : -u≤ew_err u ∧ ew_err u≤0 := by
  rcases hu.eq_or_lt with h|h
  · simp [← h,ew_err]
  · simp only [ew_err,if_pos h]
    exact ⟨(ExpWeibullLayer.error_bounds h).1,(ExpWeibullLayer.error_bounds h).2.le⟩

theorem ew_err_continuous : Continuous ew_err := by
  apply continuous_iff_continuousAt.mpr
  intro u
  rcases lt_trichotomy u 0 with h|h|h
  · apply continuousAt_const.congr
    filter_upwards [Iio_mem_nhds h] with v hv
    exact (if_neg (not_lt_of_ge hv.le)).symm
  · subst u
    have H : Tendsto (fun v : ℝ ↦ ew_err v) (𝓝 0) (𝓝 0) := by
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (g:=fun v : ℝ ↦ -|v|)
        (h:=fun _ ↦ 0) (by have h := continuous_abs.continuousAt (x:=(0:ℝ)) |>.tendsto.neg; simpa only [abs_zero,neg_zero] using h) tendsto_const_nhds
      · apply Eventually.of_forall
        intro v
        by_cases hv : 0<v
        · rw [abs_of_pos hv]; exact (ew_err_bounds v hv.le).1
        · simp [ew_err,hv,neg_nonpos.mpr (abs_nonneg v)]
      · exact Eventually.of_forall fun v ↦ by
          by_cases hv : 0<v
          · exact (ew_err_bounds v hv.le).2
          · simp [ew_err,hv]
    change Tendsto ew_err (𝓝 0) (𝓝 (ew_err 0))
    have he : ew_err 0=0 := by simp [ew_err]
    rwa [he]
  · have hc : ContinuousAt ExpWeibullLayer.error u := by
      unfold ExpWeibullLayer.error
      have h1 : 1-exp (-u)≠0 := (sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos h))).ne'
      fun_prop (disch := first | exact h.ne' | exact h1)
    apply hc.congr
    filter_upwards [Ioi_mem_nhds h] with v hv
    exact (if_pos hv).symm

theorem ew_loss_continuous : Continuous ew_loss := (continuous_id.max continuous_const).add ew_err_continuous

theorem ew_err_norm (u : ℝ) (hu : 0≤u) : ‖ew_err u‖≤u := by
  rw [Real.norm_eq_abs,abs_of_nonpos (ew_err_bounds u hu).2]
  linarith [(ew_err_bounds u hu).1]
theorem ew_loss_norm (u : ℝ) (hu : 0≤u) : ‖ew_loss u‖≤u := by
  unfold ew_loss
  rw [max_eq_left hu,Real.norm_eq_abs,abs_of_nonneg (by linarith [(ew_err_bounds u hu).1])]
  linarith [(ew_err_bounds u hu).2]

theorem ew_loss_eq {u : ℝ} (hu : 0<u) : ew_loss u=log (expQ u) := by
  unfold ew_loss ew_err ExpWeibullLayer.error
  rw [max_eq_left hu.le,ite_eq_left hu,expQ_identity hu.ne',log_div
    (sub_ne_zero.mpr (ne_of_gt (one_lt_exp_iff.mpr hu))) hu.ne']
  have he : exp u-1=exp u*(1-exp (-u)) := by
    rw [exp_neg]
    field_simp [exp_ne_zero]
  rw [he,log_mul (exp_ne_zero _) (sub_ne_zero.mpr
    (ne_of_gt (exp_lt_one_iff.mpr (neg_neg_of_pos hu)))),log_exp]
  ring

theorem ew_expQ_pos_all (u : ℝ) : 0<expQ u := by
  rcases lt_trichotomy u 0 with h|h|h
  · rw [expQ_identity h.ne]
    exact div_pos_of_neg_of_neg (sub_neg.mpr (exp_lt_one_iff.mpr h)) h
  · simp [h,expQ_zero]
  · rw [expQ_identity h.ne']
    exact div_pos (sub_pos.mpr (one_lt_exp_iff.mpr h)) h

noncomputable def ew_slope (u : ℝ) := deriv expQ u/expQ u

theorem ew_slope_continuous : Continuous ew_slope := by
  unfold ew_slope
  exact (show Continuous (deriv expQ) from (show Differentiable ℝ (deriv expQ) from fun x ↦ (expQ_second_moment x).differentiableAt).continuous).div
    (show Continuous expQ from (show Differentiable ℝ expQ from fun x ↦ (expQ_first_moment x).differentiableAt).continuous)
    (fun x ↦ (ew_expQ_pos_all x).ne')

theorem ew_slope_zero : ew_slope 0=1/2 := by
  have h := quotient_identity_second 0
  simp only [zero_mul,add_zero,exp_zero] at h
  unfold ew_slope
  rw [expQ_zero,div_one]
  linarith

theorem ew_loss_deriv {u : ℝ} (hu : 0<u) : HasDerivAt ew_loss (ew_slope u) u := by
  have h := (expQ_first_moment u).log (ew_expQ_pos_all u).ne'
  rw [← (expQ_first_moment u).deriv] at h
  apply h.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hu] with x hx
  exact ew_loss_eq hx

theorem ew_slope_pos {u : ℝ} (hu : 0<u) : 0<ew_slope u := by
  unfold ew_slope
  apply div_pos _ (ew_expQ_pos_all u)
  have h := quotient_identity u
  rw [expQ_identity hu.ne'] at h
  have h' := add_one_le_exp (-u)
  have h'' : 1-u<exp (-u) := by
    have hne : -u≠0 := neg_ne_zero.mpr hu.ne'
    simpa [add_comm,sub_eq_add_neg] using Real.add_one_lt_exp hne
  have H := mul_lt_mul_of_pos_left h'' (exp_pos u)
  rw [← exp_add,add_neg_cancel,exp_zero] at H
  have hU : 0<u*deriv expQ u := by
    have H' := congrArg (fun x : ℝ ↦ x*u) h
    change ((exp u-1)/u + u*deriv expQ u)*u=exp u*u at H'
    have he := (div_mul_cancel₀ (exp u-1) hu.ne')
    by_contra! hbad
    nlinarith only [H,H',he,mul_nonpos_of_nonpos_of_nonneg hbad hu.le]
  exact pos_of_mul_pos_right hU hu.le

namespace EW
noncomputable scoped instance kernel : LayerKernel where
  loss := ew_loss
  err := ew_err
  slope := ew_slope
  loss_continuous := ew_loss_continuous
  err_continuous := ew_err_continuous
  loss_norm := ew_loss_norm
  err_norm := ew_err_norm
  loss_nonneg := fun hu ↦ by
    unfold ew_loss
    rw [max_eq_left hu]
    linarith [(ew_err_bounds _ hu).1]
  slope_continuous := ew_slope_continuous
  slope_zero_pos := by rw [ew_slope_zero]; norm_num
  slope_pos := ew_slope_pos
  loss_deriv := ew_loss_deriv
end EW

namespace Burr
noncomputable def L (u : ℝ) := log (1+max u 0)
noncomputable def D (u : ℝ) := (1+max u 0)⁻¹

theorem L_cont : Continuous L := (continuous_const.add (continuous_id.max continuous_const)).log (fun u ↦
  (add_pos_of_pos_of_nonneg one_pos (le_max_right _ _)).ne')

theorem L_nonneg {u : ℝ} (hu : 0≤u) : 0≤L u := by
  unfold L; rw [max_eq_left hu]; exact log_nonneg (by linarith)

theorem L_norm (u : ℝ) (hu : 0≤u) : ‖L u‖≤u := by
  rw [Real.norm_of_nonneg (L_nonneg hu),L,max_eq_left hu]
  linarith [log_le_sub_one_of_pos (show 0<1+u by linarith)]

theorem D_cont : Continuous D := (continuous_const.add (continuous_id.max continuous_const)).inv₀ (fun u ↦
  (add_pos_of_pos_of_nonneg one_pos (le_max_right _ _)).ne')

theorem D_pos (u : ℝ) : 0<D u := inv_pos.mpr (add_pos_of_pos_of_nonneg one_pos (le_max_right _ _))

theorem L_deriv {u : ℝ} (hu : 0<u) : HasDerivAt L (D u) u := by
  have h := ((hasDerivAt_id u).const_add 1).log (show 1+u≠0 by positivity)
  unfold D
  rw [max_eq_left hu.le]
  have h' : HasDerivAt (fun x : ℝ ↦ log (1+x)) (1+u)⁻¹ u := by simpa [id,one_div] using h
  apply h'.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hu] with x hx
  simp [L,max_eq_left hx.le]

noncomputable scoped instance kernel : LayerKernel where
  loss := L
  err := fun u ↦ -L u
  slope := D
  loss_continuous := L_cont
  err_continuous := L_cont.neg
  loss_norm := L_norm
  err_norm := fun u hu ↦ by rw [norm_neg]; exact L_norm u hu
  loss_nonneg := L_nonneg
  slope_continuous := D_cont
  slope_zero_pos := D_pos 0
  slope_pos := fun _ ↦ D_pos _
  loss_deriv := L_deriv
end Burr

#print axioms EW.kernel
#print axioms Burr.kernel
end Asymptotics.LeftLayerKernel
