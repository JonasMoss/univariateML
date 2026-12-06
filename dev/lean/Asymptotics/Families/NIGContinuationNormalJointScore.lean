module

public import Asymptotics.Families.NIGBoundaryNormalSeam
public import Asymptotics.Families.NIGBoundaryNormalInformation
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology Set
open Asymptotics.NIGBoundaryNormalSeam Asymptotics.NIGBoundaryNormalInformation
namespace Asymptotics.NIGContinuationNormalJointScore

/-- Actual location/variance transformations are included in the smooth
normal seam. The standardized normal truth is (c,v,A,B)=(0,1,0,0). -/
noncomputable def smoothJoint (m v a b s x : ℝ) :=
  smoothSecond (a*s) (b*s) ((x-m*s)/sqrt (1+v*s))-log (1+v*s)/2

/-- Joint first derivative of the second-order smooth proxy. -/
theorem smooth_joint_derivative (m v a b x : ℝ) :
    HasDerivAt (fun s ↦ smoothJoint m v a b s x) (projection m v a b x) 0 := by
  let V (s : ℝ) := 1+v*s
  let Y (s : ℝ) := (x-m*s)/sqrt (V s)
  let A (s : ℝ) := a*s
  let B (s : ℝ) := b*s
  have hV : HasDerivAt V v 0 := by unfold V; simpa using ((hasDerivAt_id (0:ℝ)).const_mul v).const_add 1
  have hV0 : V 0=1 := by simp [V]
  have hY : HasDerivAt Y (-m-v*x/2) 0 := by
    have H := (((hasDerivAt_id (0:ℝ)).const_mul m).const_sub x).div
      (hV.sqrt (by rw [hV0]; norm_num)) (by rw [hV0,sqrt_one]; norm_num)
    convert H using 1
    · rfl
    · simp [hV0]
      ring
  have hY0 : Y 0=x := by simp [Y,V]
  have hA : HasDerivAt A a 0 := by unfold A; simpa using (hasDerivAt_id (0:ℝ)).const_mul a
  have hB : HasDerivAt B b 0 := by unfold B; simpa using (hasDerivAt_id (0:ℝ)).const_mul b
  have hA0 : A 0=0 := by simp [A]
  have hB0 : B 0=0 := by simp [B]
  have hD : HasDerivAt (fun s ↦ D (A s) (B s) (Y s)) (2*a*x+b*x^2) 0 := by
    have H := (((hA.mul hY).const_add 1).pow 2).add (hB.mul (hY.pow 2))
    convert H using 1
    · funext s
      rfl
    · simp [hA0,hB0,hY0]
      ring
  have hD0 : D (A 0) (B 0) (Y 0)=1 := by simp [D,hA0,hB0]
  have hS := hD.sqrt (by rw [hD0]; norm_num)
  have hlogD := hD.log (by rw [hD0]; norm_num)
  have hlogV := hV.log (by rw [hV0]; norm_num)
  have hden := (hS.add_const 1).add (hA.mul hY)
  have hrat := (hY.pow 2).div hden (by
    change sqrt (D (A 0) (B 0) (Y 0))+1+A 0*Y 0≠0
    rw [hD0,hA0,sqrt_one]; norm_num)
  have hBes := (hB.const_mul 3).div (hS.const_mul 8) (by rw [hD0,sqrt_one]; norm_num)
  have hB2 := ((hB.pow 2).const_mul 3).div (hD.const_mul 16) (by rw [hD0]; norm_num)
  have H := ((((((hasDerivAt_const (0:ℝ) (-log (2*π)/2)).sub
    ((hlogD.const_mul 3).div_const 4)).sub hrat).add hBes).sub hB2).sub (hlogV.div_const 2))
  convert H using 1
  · funext s
    unfold smoothJoint smoothSecond smoothLog
    simp only [Pi.add_apply,Pi.sub_apply,Pi.mul_apply,Pi.div_apply,Pi.pow_apply,A,B,Y,V]
  · simp only [Pi.add_apply,Pi.mul_apply,Pi.pow_apply,hA0,hB0,hY0,hD0,hV0,
      sqrt_one,mul_zero,zero_mul,add_zero,sub_zero,projection]
    norm_num [D]
    ring

#print axioms smooth_joint_derivative
end Asymptotics.NIGContinuationNormalJointScore
end
