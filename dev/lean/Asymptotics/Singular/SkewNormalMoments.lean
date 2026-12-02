module

public import Asymptotics.Singular.SkewNormal
public import Asymptotics.Face.StudentT
public import Mathlib.MeasureTheory.SpecificCodomains.WithLp

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.Chaining
open scoped NNReal ENNReal

namespace Asymptotics.Singular.SkewNormal

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "ν" => gaussianReal 0 1

@[expose] noncomputable def H3 (y : ℝ) : ℝ := y^3-3*y

/-- Candidate score at the symmetry plane, in the actual centred
coordinates. The derivative identity is established separately. -/
@[expose] noncomputable def symmetryScore (x μ σ : ℝ) : V :=
  let y := (x-μ)/σ
  WithLp.toLp 2 ![y/σ,(y^2-1)/σ,H3 y/6]

@[expose] noncomputable def score (x : ℝ) : V := symmetryScore x 0 1

@[expose] noncomputable def truth : V := WithLp.toLp 2 ![0,1,0]

theorem gstar_pos : 0 < gstar := by unfold gstar; positivity [b_pos,c_pos,k_pos]

theorem truth_mem : truth ∈ centeredDomain := by simp [truth,centeredDomain,gstar_pos]

@[expose] noncomputable def parameter : InteriorPoint V :=
  ⟨centeredDomain,centeredDomain_open,truth,truth_mem⟩

@[expose] noncomputable def information (σ : ℝ) : Matrix (Fin 3) (Fin 3) ℝ :=
  Matrix.diagonal ![σ⁻¹^2,2*σ⁻¹^2,1/6]

theorem information_posDef {σ : ℝ} (hσ : 0 < σ) : (information σ).PosDef := by
  apply Matrix.posDef_diagonal_iff.mpr
  intro i
  fin_cases i <;> simp [information] <;> positivity

private theorem gaussian_poly_integrable (p : Polynomial ℝ) :
    Integrable (fun x ↦ p.eval x) ν := by
  induction p using Polynomial.induction_on' with
  | add p q hp hq =>
    have he : (fun x ↦ (p+q).eval x) = (fun x ↦ p.eval x) + (fun x ↦ q.eval x) := by
      funext x; simp
    rw [he]; exact hp.add hq
  | monomial n a =>
    simpa only [Polynomial.eval_monomial] using
      (Asymptotics.Face.StudentT.gaussian_power_integrable n).const_mul a

private noncomputable def Epoly (p : Polynomial ℝ) : ℝ :=
  ∫ x, p.eval x ∂ν

private theorem Epoly_add (p q : Polynomial ℝ) : Epoly (p+q) = Epoly p + Epoly q := by
  unfold Epoly
  simp only [Polynomial.eval_add, integral_add (gaussian_poly_integrable p) (gaussian_poly_integrable q)]

private theorem gaussian_odd_moment (n : ℕ) (hn : Odd n) :
    (∫ x : ℝ, x^n ∂gaussianReal 0 1) = 0 := by
  have he := gaussianReal_map_neg (μ := 0) (v := 1)
  simp only [neg_zero] at he
  have h := integral_map (μ := gaussianReal 0 1) (φ := fun x : ℝ ↦ -x)
    (by fun_prop) (f := fun x : ℝ ↦ x^n) (by fun_prop)
  rw [he] at h
  have he' : (fun x : ℝ ↦ (-x)^n) = fun x ↦ -(x^n) := by
    funext x
    exact hn.neg_pow x
  change (∫ x : ℝ, x^n ∂gaussianReal 0 1) = ∫ x : ℝ, (-x)^n ∂gaussianReal 0 1 at h
  rw [he', integral_neg] at h
  linarith

private theorem Epoly_monomial (n : ℕ) (a : ℝ) :
    Epoly (Polynomial.monomial n a) =
      a*(∫ x : ℝ, x^n ∂ν) := by
  unfold Epoly
  simp only [Polynomial.eval_monomial, integral_const_mul]

private noncomputable def projPoly (v : V) : Polynomial ℝ :=
  Polynomial.monomial 0 (-v 1) + Polynomial.monomial 1 (v 0-v 2/2) +
    Polynomial.monomial 2 (v 1) + Polynomial.monomial 3 (v 2/6)

private theorem projPoly_eval (v : V) (x : ℝ) : (projPoly v).eval x = ⟪score x,v⟫ := by
  simp [projPoly,score,symmetryScore,H3,PiLp.inner_apply,Fin.sum_univ_three]
  ring

theorem projection_mean (v : V) : (∫ x, ⟪score x,v⟫ ∂ν) = 0 := by
  simp_rw [← projPoly_eval]
  change Epoly (projPoly v) = 0
  simp only [projPoly,Epoly_add,Epoly_monomial]
  have h0 : (∫ x : ℝ, x^0 ∂ν) = 1 := by simp
  rw [h0, gaussian_odd_moment 1 (by decide), Asymptotics.Face.StudentT.gaussian_even_moments.1,
    gaussian_odd_moment 3 (by decide)]
  try rw [gaussian_odd_moment 5 (by decide), Asymptotics.Face.StudentT.gaussian_even_moments.2.1,
    Asymptotics.Face.StudentT.gaussian_even_moments.2.2.1]
  ring

theorem projection_memLp (v : V) : MemLp (fun x ↦ ⟪score x,v⟫) 2 ν := by
  simp_rw [← projPoly_eval]
  refine (memLp_two_iff_integrable_sq (by fun_prop)).mpr ?_
  simp_rw [← Polynomial.eval_pow]
  exact gaussian_poly_integrable _

theorem projection_second (v : V) :
    (∫ x, ⟪score x,v⟫^2 ∂ν) = (v 0)^2 + 2*(v 1)^2 + (v 2)^2/6 := by
  simp_rw [← projPoly_eval, ← Polynomial.eval_pow]
  change Epoly (projPoly v ^ 2) = _
  rw [show projPoly v ^ 2 =
      Polynomial.monomial 0 ((v 1)^2) +
      Polynomial.monomial 1 (-2*v 1*(v 0-v 2/2)) +
      Polynomial.monomial 2 ((v 0-v 2/2)^2-2*(v 1)^2) +
      Polynomial.monomial 3 (2*v 1*(v 0-v 2/2)-v 1*v 2/3) +
      Polynomial.monomial 4 ((v 1)^2+2*(v 0-v 2/2)*(v 2/6)) +
      Polynomial.monomial 5 (v 1*v 2/3) +
      Polynomial.monomial 6 ((v 2/6)^2) by
    apply Polynomial.funext
    intro x
    simp [projPoly]
    ring]
  simp only [Epoly_add,Epoly_monomial]
  have h0 : (∫ x : ℝ, x^0 ∂ν) = 1 := by simp
  rw [h0, gaussian_odd_moment 1 (by decide), Asymptotics.Face.StudentT.gaussian_even_moments.1,
    gaussian_odd_moment 3 (by decide)]
  try rw [gaussian_odd_moment 5 (by decide), Asymptotics.Face.StudentT.gaussian_even_moments.2.1,
    Asymptotics.Face.StudentT.gaussian_even_moments.2.2.1]
  ring

theorem score_continuous : Continuous score := by
  unfold score symmetryScore H3
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

theorem score_lp : MemLp score 2 ν := by
  apply memLp_piLp_iff.mpr
  intro i
  have he : (fun x ↦ score x i) =
      fun x ↦ ⟪score x, EuclideanSpace.single i 1⟫ := by
    funext x
    rw [real_inner_comm,EuclideanSpace.inner_single_left]
    simp
  rw [he]
  exact projection_memLp _

theorem information_inner (v : V) :
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1) v,v⟫ =
      (v 0)^2 + 2*(v 1)^2 + (v 2)^2/6 := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  simp [information,Matrix.mulVec, dotProduct,Fin.sum_univ_three]
  ring

theorem scoreMoments : ScoreMoments ν score (information 1) := by
  refine ⟨information_posDef one_pos,score_continuous.measurable,projection_memLp,projection_mean,?_⟩
  intro v
  rw [← covariance_self (projection_memLp v).aemeasurable,
    covariance_eq_sub (projection_memLp v) (projection_memLp v),projection_mean,mul_zero,sub_zero]
  simpa [pow_two,information_inner] using projection_second v

end Asymptotics.Singular.SkewNormal
end
