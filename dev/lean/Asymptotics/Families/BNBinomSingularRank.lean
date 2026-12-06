module

public import Asymptotics.Families.BNBinomSingularChart
import Mathlib.Analysis.Calculus.Deriv.Pow

set_option linter.style.header false

public section

open Real
namespace Asymptotics.BNBinomSingularRank

/-- Directional derivative of the adjacent probability ratio in the
squared-contrast chart at the diagonal. -/
@[expose] noncomputable def stepDirection (m a u v w : ℝ) (j : ℕ) : ℝ :=
  ((2*(m+j)*u-w)*(a+2*m+j)-(m+j)^2*(v+2*u))/(a+2*m+j)^2

theorem step_direction_deriv (m a u v w : ℝ) (hm : 0 < m) (ha : 0 < a) (j : ℕ) :
    HasDerivAt (fun h : ℝ ↦ ((m+h*u+j)^2-h*w)/(a+h*v+2*(m+h*u)+j))
      (stepDirection m a u v w j) 0 := by
  have h1 := ((hasDerivAt_id (0:ℝ)).mul_const u).const_add m
  have h2 := ((h1.add_const (j:ℝ)).pow 2).sub ((hasDerivAt_id (0:ℝ)).mul_const w)
  have h3 := ((((hasDerivAt_id (0:ℝ)).mul_const v).const_add a).add (h1.const_mul 2)).add_const (j:ℝ)
  convert h2.div h3 (show a+(0:ℝ)*v+2*(m+0*u)+j ≠ 0 by ring_nf; positivity) using 1
  · funext h
    simp only [Pi.div_apply,Pi.sub_apply,Pi.pow_apply,Pi.add_apply,id_eq]
  · simp [stepDirection]

/-- The first three cell ratios have injective directional derivative at
the seam. This verifies the algebraic rank of the quotient chart without
assuming differentiability of the normalizing mass. -/
theorem quotient_direction_injective {m a u v w : ℝ} (hm : 0 < m) (ha : 0 < a)
    (h0 : stepDirection m a u v w 0 = 0)
    (h1 : stepDirection m a u v w 1 = 0)
    (h2 : stepDirection m a u v w 2 = 0) :
    u = 0 ∧ v = 0 ∧ w = 0 := by
  let A := a+m
  have hA : 0 < A := add_pos ha hm
  have hh (j : ℕ) (h : stepDirection m a u v w j=0) :
      -v*(m+j)^2+(2*u*A-w)*(m+j)-w*A=0 := by
    unfold stepDirection at h
    have h' := (div_eq_zero_iff.mp h).resolve_right (pow_ne_zero 2 (by positivity))
    dsimp [A]
    linarith [show -v*(m+j)^2+(2*u*(a+m)-w)*(m+j)-w*(a+m) =
      (2*(m+j)*u-w)*(a+2*m+j)-(m+j)^2*(v+2*u) by ring]
  have e0 := hh 0 h0
  have e1 := hh 1 h1
  have e2 := hh 2 h2
  norm_num at e0 e1 e2
  have hv : v=0 := by
    have he : (-v*(m+2)^2+(2*u*A-w)*(m+2)-w*A)-
        2*(-v*(m+1)^2+(2*u*A-w)*(m+1)-w*A)+
        (-v*m^2+(2*u*A-w)*m-w*A) = -2*v := by ring
    linarith
  subst v
  simp at e0 e1
  have he : 2*u*A-w=0 := by nlinarith
  rw [he,zero_mul,zero_sub,neg_eq_zero] at e0
  have hw : w=0 := (mul_eq_zero.mp e0).resolve_right hA.ne'
  subst w
  have hu : u=0 := by
    have hh : (2*u)*A=0 := by linarith
    have h2 := (mul_eq_zero.mp hh).resolve_right hA.ne'
    linarith
  exact ⟨hu,rfl,rfl⟩

end Asymptotics.BNBinomSingularRank
end
