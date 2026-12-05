module

public import Asymptotics.Families.BNBinomOrdered
import Mathlib.Analysis.Calculus.Deriv.Inv

set_option linter.style.header false

public section

open Real
namespace Asymptotics.BNBinomPoissonCorner

/-- The zero-cell adjacent odds are the exact coordinate for the Poisson
mean at the apex, not the finite beta-negative-binomial population mean. -/
@[expose] noncomputable def step (m u v : ℝ) (j : ℕ) :=
  m*(1+j*u)*(1+j*v)/(1+j*m*u*v)

theorem step_actual {r a b : ℝ} (hr : 0<r) (ha : 0<a) (hb : 0<b) (j : ℕ) :
    BNBinomOrdered.step (r,a,b) j =
      step (r*b/(a+r+b)) r⁻¹ b⁻¹ j := by
  unfold BNBinomOrdered.step step
  have hS : 0<a+r+b := by positivity
  have hSj : 0<a+r+b+j := by positivity
  have hden : 1+(j:ℝ)*(r*b/(a+r+b))*r⁻¹*b⁻¹ =
      (a+r+b+j)/(a+r+b) := by field_simp [hr.ne',hb.ne',hS.ne']
  rw [hden]
  field_simp [hr.ne',hb.ne',hS.ne',hSj.ne']

theorem step_face (m : ℝ) (j : ℕ) : step m 0 0 j = m := by simp [step]

theorem step_direction (m z u v : ℝ) (j : ℕ) :
    HasDerivAt (fun h : ℝ ↦ step (m+h*z) (h*u) (h*v) j)
      (z+(j:ℝ)*m*(u+v)) 0 := by
  have h1 := ((hasDerivAt_id (0:ℝ)).mul_const z).const_add m
  have h2 := (hasDerivAt_id (0:ℝ)).mul_const u
  have h3 := (hasDerivAt_id (0:ℝ)).mul_const v
  have h4 := (h2.const_mul (j:ℝ)).const_add 1
  have h5 := (h3.const_mul (j:ℝ)).const_add 1
  have h6 := ((((h1.const_mul (j:ℝ)).mul h2).mul h3)).const_add 1
  convert ((h1.mul h4).mul h5).div h6 (by simp) using 1
  · funext h
    simp [step]
  · simp
    ring

/-- All adjacent rates have the same one-dimensional null space:
opposite first-order changes of the reciprocal labels are invisible. -/
theorem step_rank {m z u v : ℝ} (hm : 0<m)
    (h0 : z+0*m*(u+v)=0) (h1 : z+1*m*(u+v)=0) :
    z=0 ∧ u+v=0 := by
  simp at h0
  rw [h0,zero_add,one_mul] at h1
  exact ⟨h0,(mul_eq_zero.mp h1).resolve_left hm.ne'⟩

end Asymptotics.BNBinomPoissonCorner
end
