module

public import Asymptotics.Families.GEVSeamHessian
import all Asymptotics.Families.GEVSeamHessian

set_option linter.style.header false
public section
open Set Filter Topology Real
open scoped ContDiff

namespace Asymptotics.GEVRegular

theorem seamLogGap_D_eq {w : ℝ} (hw : -1/2<w) :
    deriv seamLogGap w=(1+w)⁻¹ := by
  have he : seamLogGap=ᶠ[𝓝 w] (fun w ↦ log (1+w)) := by
    filter_upwards [Ioi_mem_nhds hw] with t ht
    exact seamLogGap_eq ht.le
  rw [he.deriv_eq]
  have h := ((hasDerivAt_id w).const_add 1).log (by change 1+w≠0; linarith)
  simpa [one_div] using h.deriv

theorem seamLogGap_DD_eq {w : ℝ} (hw : -1/2<w) :
    deriv (deriv seamLogGap) w= -((1+w)⁻¹)^2 := by
  have he : deriv seamLogGap=ᶠ[𝓝 w] (fun w ↦ (1+w)⁻¹) := by
    filter_upwards [Ioi_mem_nhds hw] with t ht
    exact seamLogGap_D_eq ht
  rw [he.deriv_eq]
  have h := (hasDerivAt_inv (show 1+w≠0 by linarith)).comp w
    ((hasDerivAt_id w).const_add 1)
  simpa [inv_pow,div_eq_mul_inv,Function.comp_def] using h.deriv

theorem seamLogGap_D_zero : deriv seamLogGap 0=1 := by
  rw [seamLogGap_D_eq (by norm_num : (-1/2:ℝ)<0)]
  norm_num

theorem seamLogGap_DD_zero : deriv (deriv seamLogGap) 0= -1 := by
  rw [seamLogGap_DD_eq (by norm_num : (-1/2:ℝ)<0)]
  norm_num

theorem seamLogGap_DDD_zero :
    HasDerivAt (deriv (deriv seamLogGap)) 2 0 := by
  have he : deriv (deriv seamLogGap)=ᶠ[𝓝 0] (fun w ↦ -((1+w)⁻¹)^2) := by
    filter_upwards [Ioi_mem_nhds (by norm_num : (-1/2:ℝ)<0)] with t ht
    exact seamLogGap_DD_eq ht
  have h := (((hasDerivAt_inv (show 1+(0:ℝ)≠0 by norm_num)).comp 0
    ((hasDerivAt_id (0:ℝ)).const_add 1)).pow 2).neg
  have h' : HasDerivAt (fun w : ℝ ↦ -((1+w)⁻¹)^2) 2 0 := by
    convert h using 1
    · funext x; simp [Function.comp_def,Pi.neg_apply,Pi.pow_apply,inv_pow]
    · norm_num [Function.comp_def,Pi.neg_apply,Pi.pow_apply]
  exact h'.congr_of_eventuallyEq he

private theorem logGap_mul_slope (w : ℝ) : seamLogGap w=w*seamSlope w := by
  by_cases h : w=0
  · subst w; rw [seamLogGap_eq (by norm_num : (-1/2:ℝ)≤0)]; norm_num
  · rw [seamSlope_nonzero h]
    field_simp

private theorem logGap_deriv_identity (w : ℝ) :
    deriv seamLogGap w=seamSlope w+w*deriv seamSlope w := by
  have h := (hasDerivAt_id w).mul (slope_derivative w)
  rw [show seamLogGap=fun w ↦ w*seamSlope w from funext logGap_mul_slope]
  have he : id*seamSlope=(fun w : ℝ ↦ w*seamSlope w) := by funext z; rfl
  rw [he] at h
  simpa only [id_eq,one_mul] using h.deriv

private theorem logGap_second_identity (w : ℝ) :
    deriv (deriv seamLogGap) w=2*deriv seamSlope w+w*deriv (deriv seamSlope) w := by
  have h := (slope_derivative w).add ((hasDerivAt_id w).mul (slope_second w))
  rw [show deriv seamLogGap=fun w ↦ seamSlope w+w*deriv seamSlope w from funext logGap_deriv_identity]
  have he : deriv (fun w ↦ seamSlope w+w*deriv seamSlope w) w =
      deriv seamSlope w+(1*deriv seamSlope w+w*deriv (deriv seamSlope) w) := by
    have he' : seamSlope+id*deriv seamSlope=(fun w : ℝ ↦ seamSlope w+w*deriv seamSlope w) := by
      funext z; rfl
    rw [he'] at h
    simpa only [id_eq,one_mul] using h.deriv
  rw [he]
  ring

theorem seamSlope_D_zero : deriv seamSlope 0= -1/2 := by
  have h := logGap_second_identity 0
  rw [seamLogGap_DD_zero,zero_mul,add_zero] at h
  linarith

theorem seamSlope_DD_zero : deriv (deriv seamSlope) 0=2/3 := by
  have hc : ContDiff ℝ 1 (deriv seamSlope) := by
    have H := contDiff_succ_iff_deriv.mp (show ContDiff ℝ (1+1) seamSlope from
      by rw [show (1+1:ℕ∞ω)=2 by norm_num]; exact seamSlope_contDiff)
    exact H.2.2
  have hcont := (contDiff_one_iff_deriv.mp hc).2
  have hmult : HasDerivAt (fun w : ℝ ↦ w*deriv (deriv seamSlope) w)
      (deriv (deriv seamSlope) 0) 0 := by
    rw [hasDerivAt_iff_tendsto_slope]
    refine hcont.continuousAt.tendsto.mono_left nhdsWithin_le_nhds |>.congr' ?_
    filter_upwards [self_mem_nhdsWithin] with w hw
    have hw0 : w≠0 := hw
    rw [slope_def_field]
    simp [hw0]
  have h := ((slope_second 0).const_mul 2).add hmult
  have h' : HasDerivAt (deriv (deriv seamLogGap)) (3*deriv (deriv seamSlope) 0) 0 := by
    rw [show deriv (deriv seamLogGap)=fun w ↦ 2*deriv seamSlope w+w*deriv (deriv seamSlope) w
      from funext logGap_second_identity]
    convert h using 1
    ring
  have he := h'.unique seamLogGap_DDD_zero
  linarith

/-- Velocity and its second parameter derivative at the centered, unit
Gumbel truth, in physical directions (mu,sigma,xi). -/
@[expose] noncomputable def seamVelocity (h : Param) (x : ℝ) : ℝ :=
  -h.1-h.2.1*x-h.2.2*x^2/2

@[expose] noncomputable def seamVelocityD (h : Param) (x : ℝ) : ℝ :=
  -h.2.1-h.2.2*x

@[expose] noncomputable def seamAcceleration (h : Param) (x : ℝ) : ℝ :=
  2*(h.2.1+h.2.2*x)*(h.1+h.2.1*x)+(2/3)*h.2.2^2*x^3

@[expose] noncomputable def seamAccelerationD (h : Param) (x : ℝ) : ℝ :=
  2*h.2.2*(h.1+h.2.1*x)+2*(h.2.1+h.2.2*x)*h.2.1+2*h.2.2^2*x^2

theorem seamVelocity_hasDerivAt (h : Param) (x : ℝ) :
    HasDerivAt (seamVelocity h) (seamVelocityD h x) x := by
  have H := (((hasDerivAt_id x).const_mul h.2.1).const_sub (-h.1)).sub
    ((((hasDerivAt_id x).pow 2).const_mul h.2.2).div_const 2)
  convert H using 1
  · rfl
  · simp [seamVelocityD]; ring

theorem seamAcceleration_hasDerivAt (h : Param) (x : ℝ) :
    HasDerivAt (seamAcceleration h) (seamAccelerationD h x) x := by
  have h₁ := ((hasDerivAt_id x).const_mul h.2.2).const_add h.2.1
  have h₂ := ((hasDerivAt_id x).const_mul h.2.1).const_add h.1
  have H := ((h₁.mul h₂).const_mul 2).add (((hasDerivAt_id x).pow 3).const_mul ((2/3)*h.2.2^2))
  convert H using 1
  · funext z; simp [seamAcceleration,Pi.add_apply,Pi.mul_apply,Pi.pow_apply,id_eq]; ring
  · simp [seamAccelerationD,Pi.pow_apply,id_eq]; ring

theorem seam_truth_score (h : Param) (x : ℝ) :
    seamScoreD (-x) (0,1,0) h =
      seamVelocityD h x+(exp (-x)-1)*seamVelocity h x := by
  have hx : standardized (-x) (0,1,0)=x := by simp [standardized]
  unfold seamScoreD uD u wD zD
  rw [hx]
  simp only [zero_mul,zero_add,div_one,seamSlope_zero,seamSlope_D_zero,seamLogGap_D_zero]
  unfold seamVelocity seamVelocityD
  ring

theorem seam_truth_hessian (h : Param) (x : ℝ) :
    seamHessianD (-x) (0,1,0) h =
      seamAccelerationD h x-(seamVelocityD h x)^2+
      (exp (-x)-1)*seamAcceleration h x-exp (-x)*(seamVelocity h x)^2 := by
  have hx : standardized (-x) (0,1,0)=x := by simp [standardized]
  unfold seamHessianD uDD uD u wDD wD zDD zD
  rw [hx]
  simp only [zero_mul,zero_add,div_one,seamSlope_zero,seamSlope_D_zero,seamSlope_DD_zero,
    seamLogGap_D_zero,seamLogGap_DD_zero,one_mul,mul_one]
  unfold seamVelocity seamVelocityD seamAcceleration seamAccelerationD
  ring

end Asymptotics.GEVRegular
end
