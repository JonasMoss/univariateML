module
public import Asymptotics.Families.Twopiece3SgedUniformChart
import all Asymptotics.Families.Twopiece3SgedUniformChart

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Rate2MeanConstraint
open Twopiece3SgedUniformChart

/-- On normalized support, outward displacements have sum D and
difference H. The reported mean (not the support centre) is held. -/
noncomputable def width (n : ℕ) (D : ℝ) := 1+D/n
noncomputable def difference (n : ℕ) (D τ w : ℝ) :=
  2*(n:ℝ)*(1/2-halfExt (τ/n))*(1-2*w)*width n D

noncomputable def left (n : ℕ) (D τ w : ℝ) := (D-difference n D τ w)/2
noncomputable def right (n : ℕ) (D τ w : ℝ) := (D+difference n D τ w)/2

/-- Exact recovery of the mean-held constraint at every positive
sample size. This includes skew ratios tending to either endpoint:
the construction does not divide by the skew fraction. -/
theorem mean_recovery {n : ℕ} (hn : 0<n) (D τ w : ℝ) :
    let L := left n D τ w
    let R := right n D τ w
    let W := 1+(L+R)/n
    let c := -L/n+w*W
    c+halfExt (τ/n)*(1-2*w)*W=1/2 := by
  have hn' : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  dsimp [left,right]
  have he : (D-difference n D τ w)/2+(D+difference n D τ w)/2=D := by ring
  rw [he]
  unfold difference width
  field_simp [hn']
  ring

/-- The exact mean-held correction has a uniform first-order tangent
along every convergent local sequence, including w=0 and w=1. -/
theorem difference_limit {D τ w : ℕ→ℝ} {d a b : ℝ}
    (hD : Tendsto D atTop (𝓝 d)) (hτ : Tendsto τ atTop (𝓝 a))
    (hw : Tendsto w atTop (𝓝 b)) :
    Tendsto (fun n ↦ difference n (D n) (τ n) (w n)) atTop
      (𝓝 (eulerMascheroniConstant*a*(1-2*b))) := by
  let invN (n : ℕ) := (n:ℝ)⁻¹
  have hi : Tendsto invN atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have htn : Tendsto (fun n ↦ τ n/n) atTop (𝓝 0) := by
    simpa [invN,div_eq_mul_inv] using hτ.mul hi
  have hW : Tendsto (fun n ↦ width n (D n)) atTop (𝓝 1) := by
    simpa [width,invN,div_eq_mul_inv] using (hD.mul hi).const_add 1
  let f (x : ℝ) := (1/2-halfExt x)
  have hf0 : f 0=0 := by simp [f,halfExt,Gamma_one]
  have hd : HasDerivAt f (eulerMascheroniConstant/2) 0 := by
    convert halfExt_derivative.const_sub (1/2:ℝ) using 1 <;> ring
  have hs : Tendsto (dslope f 0) (𝓝 0) (𝓝 (eulerMascheroniConstant/2)) := by
    have hc := (continuousAt_dslope_same.mpr hd.differentiableAt).tendsto
    rw [dslope_same,hd.deriv] at hc
    exact hc
  have hS := hs.comp htn
  have hH := (((hτ.mul hS).const_mul 2).mul ((hw.const_mul 2).const_sub 1)).mul hW
  have he : 2*(a*(eulerMascheroniConstant/2))*(1-2*b)*1=eulerMascheroniConstant*a*(1-2*b) := by ring
  rw [he] at hH
  apply hH.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  have hh : (τ n/n)*dslope f 0 (τ n/n)=f (τ n/n) := by
    simpa [smul_eq_mul,hf0] using sub_smul_dslope f 0 (τ n/n)
  have hh' : τ n*dslope f 0 (τ n/n)=(n:ℝ)*f (τ n/n) := by
    have H := congrArg (fun x : ℝ ↦ (n:ℝ)*x) hh
    field_simp [hn'] at H
    nlinarith only [H]
  change 2*(τ n*dslope f 0 (τ n/n))*(1-2*w n)*width n (D n)=_
  rw [hh']
  unfold difference f
  ring

#print axioms mean_recovery
#print axioms difference_limit
end Asymptotics.Rate2MeanConstraint
