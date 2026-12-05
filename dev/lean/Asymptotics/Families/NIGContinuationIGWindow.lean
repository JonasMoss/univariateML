module

public import Asymptotics.Families.NIGBoundaryIGSeam
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real
namespace Asymptotics.NIGContinuationIGWindow
open Asymptotics.NIGBoundaryIGSeam UnivariateML.NIGBessel

/-- Joint moving-threshold and noise-window Bessel error. The bound uses
only inverse moments at the true side distances. -/
theorem shifted_bessel_cubic {h r s x m : ℝ} (hh : 0<h) (hr : 0<r)
    (hrs : r≤s) (hx : 2*s≤x) (hm : |m|≤s) :
    |log (normalized ((1/r)*Q h r (x-m)))-
      (3*r/(8*Q h r (x-m))-3*r^2/(16*(Q h r (x-m))^2))|
      ≤8*r^3/x^3 := by
  have hs : 0<s := hr.trans_le hrs
  have hx0 : 0<x := by linarith
  have hxm : x/2≤x-m := by linarith [(abs_le.mp hm).2]
  have hsmall : r≤x-m := by linarith
  apply (bessel_cubic hh hr hsmall).trans
  have H := div_le_div_of_nonneg_left (pow_nonneg hr.le 3)
    (pow_pos (half_pos hx0) 3) (pow_le_pow_left₀ (half_pos hx0).le hxm 3)
  convert H using 1
  ring

theorem sample_shifted_bessel_cubic {n : ℕ} {h r s m : ℝ} (hh : 0<h)
    (hr : 0<r) (hrs : r≤s) (hm : |m|≤s) (x : Fin n → ℝ)
    (hx : ∀ i,2*s≤x i) :
    |∑ i, (log (normalized ((1/r)*Q h r (x i-m)))-
      (3*r/(8*Q h r (x i-m))-3*r^2/(16*(Q h r (x i-m))^2)))|
      ≤8*r^3*(∑ i,(x i)⁻¹^3) := by
  calc
    _≤∑ i, |log (normalized ((1/r)*Q h r (x i-m)))-
      (3*r/(8*Q h r (x i-m))-3*r^2/(16*(Q h r (x i-m))^2))| :=
      Finset.abs_sum_le_sum_abs _ _
    _≤∑ i,8*r^3/(x i)^3 := Finset.sum_le_sum fun i _ ↦ shifted_bessel_cubic hh hr hrs (hx i) hm
    _=_ := by simp_rw [div_eq_mul_inv,←inv_pow]; rw [Finset.mul_sum]

/-- On the shifted IG face, the real-valued log is totalized at zero.
It cannot represent the closure likelihood for support-crossing data. -/
theorem shifted_face_zero_log {h t x m : ℝ} (hx : x≤m) :
    UnivariateML.NIGFaces.igDensity h t (x-m)=0 ∧
    log (UnivariateML.NIGFaces.igDensity h t (x-m))=0 := by
  have he : UnivariateML.NIGFaces.igDensity h t (x-m)=0 := by
    unfold UnivariateML.NIGFaces.igDensity
    exact ite_eq_right (not_lt.mpr (sub_nonpos.mpr hx))
  exact ⟨he,by rw [he,log_zero]⟩

#print axioms shifted_face_zero_log
#print axioms shifted_bessel_cubic
#print axioms sample_shifted_bessel_cubic
end Asymptotics.NIGContinuationIGWindow
end
