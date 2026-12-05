module

public import Asymptotics.Face.StudentT
import all Asymptotics.Face.StudentT
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.NIGBoundaryNormalInformation
open Asymptotics.Face.StudentT

/-- Standardized location, relative variance, A and B shape scores. -/
noncomputable def projection (m v a b x : ℝ) :=
  m*x+v*(x^2-1)/2+a*(x^3-3*x)/2+b*(x^4-6*x^2+3)/8

private noncomputable def c0 (v b : ℝ) := -v/2+3*b/8
private noncomputable def c1 (m a : ℝ) := m-3*a/2
private noncomputable def c2 (v b : ℝ) := v/2-6*b/8
private noncomputable def c3 (a : ℝ) := a/2
private noncomputable def c4 (b : ℝ) := b/8

private noncomputable def projPoly (m v a b : ℝ) : Polynomial ℝ :=
  Polynomial.monomial 0 (c0 v b)+Polynomial.monomial 1 (c1 m a)+
  Polynomial.monomial 2 (c2 v b)+Polynomial.monomial 3 (c3 a)+
  Polynomial.monomial 4 (c4 b)

private theorem proj_eval (m v a b x : ℝ) :
    (projPoly m v a b).eval x=projection m v a b x := by
  simp [projPoly,projection,c0,c1,c2,c3,c4]
  ring

theorem projection_mean (m v a b : ℝ) :
    (∫ x,projection m v a b x ∂gaussianReal 0 1)=0 := by
  simp_rw [← proj_eval]
  change Epoly (projPoly m v a b)=0
  simp only [projPoly,Epoly_add,Epoly_monomial]
  norm_num [normalMgfFactor,c0,c1,c2,c3,c4]
  ring

theorem projection_memLp (m v a b : ℝ) :
    MemLp (projection m v a b) 2 (gaussianReal 0 1) := by
  rw [show projection m v a b = (fun x ↦ (projPoly m v a b).eval x) from funext (fun x ↦ (proj_eval m v a b x).symm)]
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  simp_rw [← Polynomial.eval_pow]
  exact gaussian_poly_integrable _

/-- The full standardized normal-apex score covariance, positive definite
in all four moment coordinates. In physical mean and variance it scales
the first two entries by 1/v₀ and 1/v₀² respectively. -/
theorem projection_second (m v a b : ℝ) :
    (∫ x,(projection m v a b x)^2 ∂gaussianReal 0 1)=
      m^2+v^2/2+3*a^2/2+3*b^2/8 := by
  simp_rw [← proj_eval,← Polynomial.eval_pow]
  change Epoly (projPoly m v a b ^ 2)=_
  let p := c0 v b
  let q := c1 m a
  let r := c2 v b
  let s := c3 a
  let t := c4 b
  rw [show projPoly m v a b ^ 2 =
    Polynomial.monomial 0 (p^2)+Polynomial.monomial 1 (2*p*q)+
    Polynomial.monomial 2 (q^2+2*p*r)+Polynomial.monomial 3 (2*q*r+2*p*s)+
    Polynomial.monomial 4 (r^2+2*q*s+2*p*t)+Polynomial.monomial 5 (2*r*s+2*q*t)+
    Polynomial.monomial 6 (s^2+2*r*t)+Polynomial.monomial 7 (2*s*t)+
    Polynomial.monomial 8 (t^2) by
      apply Polynomial.funext
      intro x
      simp [projPoly,p,q,r,s,t]
      ring]
  simp only [Epoly_add,Epoly_monomial]
  norm_num [normalMgfFactor,p,q,r,s,t,c0,c1,c2,c3,c4]
  ring

abbrev V := EuclideanSpace ℝ (Fin 4)

noncomputable def score (x : ℝ) : V :=
  WithLp.toLp 2 ![x,(x^2-1)/2,(x^3-3*x)/2,(x^4-6*x^2+3)/8]

noncomputable def information : Matrix (Fin 4) (Fin 4) ℝ :=
  Matrix.diagonal ![1,1/2,3/2,3/8]

theorem information_posDef : information.PosDef := by
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  fin_cases i <;> norm_num [information]

theorem projection_eq (v : V) (x : ℝ) :
    ⟪score x,v⟫ = projection (v 0) (v 1) (v 2) (v 3) x := by
  simp [score,projection,PiLp.inner_apply,Fin.sum_univ_four]
  ring

theorem score_continuous : Continuous score := by
  unfold score
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

/-- Gaussian covariance identity in all four normal-apex coordinates. -/
theorem scoreMoments : ScoreMoments (gaussianReal 0 1) score information := by
  refine ⟨information_posDef,score_continuous.measurable,?_,?_,?_⟩
  · intro v
    simp_rw [projection_eq]
    exact projection_memLp _ _ _ _
  · intro v
    simp_rw [projection_eq]
    exact projection_mean _ _ _ _
  · intro v
    have hLp : MemLp (fun x ↦ ⟪score x,v⟫) 2 (gaussianReal 0 1) := by
      simp_rw [projection_eq]
      exact projection_memLp _ _ _ _
    have hm : (∫ x,⟪score x,v⟫ ∂gaussianReal 0 1)=0 := by
      simp_rw [projection_eq]
      exact projection_mean _ _ _ _
    rw [← covariance_self hLp.aemeasurable,covariance_eq_sub hLp hLp,hm,mul_zero,sub_zero]
    simp_rw [projection_eq]
    simp only [Pi.mul_apply]
    rw [show (∫ x, projection (v 0) (v 1) (v 2) (v 3) x *
      projection (v 0) (v 1) (v 2) (v 3) x ∂gaussianReal 0 1)=
      _ from by simp_rw [← pow_two]; exact projection_second _ _ _ _]
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    simp [information,Matrix.mulVec,dotProduct,Fin.sum_univ_four]
    ring

#print axioms scoreMoments
#print axioms projection_mean
#print axioms projection_memLp
#print axioms projection_second
end Asymptotics.NIGBoundaryNormalInformation
end
