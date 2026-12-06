module

public import Asymptotics.Families.BetaBinomialPoissonEffective
public import Asymptotics.Families.PoissonCornerCellConsistency
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real MeasureTheory ProbabilityTheory
open scoped NNReal InnerProductSpace
open RealInnerProductSpace
namespace Asymptotics.Disc2PoissonScores

open BetaBinomialPoissonEffective (C1 C2)

noncomputable def dispersionScore (m : ℝ) (k : ℕ) : ℝ :=
  ((k:ℝ)*(k-1)-m^2)/2

theorem dispersion_eq (m : ℝ) (k : ℕ) :
    dispersionScore m k=C2 m k/2+m*C1 m k := by
  unfold dispersionScore C1 C2
  ring

theorem dispersion_difference (m : ℝ) (k : ℕ) :
    dispersionScore m (k+1)-dispersionScore m k=k := by
  simp only [dispersionScore,Nat.cast_succ]
  ring

theorem C1_integrable (r : ℝ≥0) : Integrable (C1 r) (poissonMeasure r) := by
  unfold C1
  exact (Face.NBinom.integrable_power r 1 |>.congr (ae_of_all _ (fun k ↦ pow_one (k:ℝ)))).sub
    (integrable_const _)

theorem C2_integrable (r : ℝ≥0) : Integrable (C2 r) (poissonMeasure r) := by
  unfold C2
  exact ((Face.NBinom.integrable_power r 2).sub ((Face.NBinom.integrable_power r 1 |>.congr
    (ae_of_all _ (fun k ↦ pow_one (k:ℝ)))).const_mul (2*(r:ℝ)+1))).add (integrable_const _)

theorem dispersion_centered (r : ℝ≥0) :
    (∫ k,dispersionScore r k ∂poissonMeasure r)=0 := by
  simp_rw [dispersion_eq]
  rw [integral_add ((C2_integrable r).div_const 2) ((C1_integrable r).const_mul r),
    integral_div,BetaBinomialPoissonEffective.C2_mean,integral_const_mul,
    BetaBinomialPoissonEffective.C1_mean]
  ring

/-- Hypergeometric and beta-negative-binomial first-ratio charts have
opposite signs of the combined dispersion. Their candidate centered
score is determined uniquely by the adjacent differences. -/
theorem centered_score_unique (r : ℝ≥0) (s : ℝ) (f : ℕ→ℝ)
    (_hf : Integrable f (poissonMeasure r)) (hm : (∫ k,f k ∂poissonMeasure r)=0)
    (hd : ∀ k, f (k+1)-f k=s*k) :
    f=fun k ↦ s*dispersionScore r k := by
  let c := f 0-s*dispersionScore r 0
  have he (k : ℕ) : f k=s*dispersionScore r k+c := by
    induction k with
    | zero => simp [c]
    | succ k ih =>
      have h := hd k
      linear_combination h+ih-s*dispersion_difference (r:ℝ) k
  have hI : Integrable (dispersionScore r) (poissonMeasure r) := by
    change Integrable (fun k ↦ dispersionScore r k) _
    simp_rw [dispersion_eq]
    exact ((C2_integrable r).div_const 2).add ((C1_integrable r).const_mul r)
  have h := hm
  simp_rw [he] at h
  rw [integral_add (hI.const_mul s) (integrable_const c),integral_const_mul,dispersion_centered] at h
  simp at h
  funext k
  rw [he,h,add_zero]

/-- Exact second-order discrepancy after coalescing the two reciprocal
margins. This is before any mass normalization or stochastic expansion. -/
theorem hyper_step_difference {m u v j : ℝ} (h : 1+j*m*u*v≠0) :
    m*(1-j*u)*(1-j*v)/(1+j*m*u*v)-m*(1-j*(u+v)) =
      m*u*v*(j^2-j*m*(1-j*(u+v)))/(1+j*m*u*v) := by
  apply (eq_div_iff h).mpr
  rw [sub_mul,div_mul_cancel₀ _ h]
  ring

theorem bnbinom_step_difference {m u v j : ℝ} (h : 1+j*m*u*v≠0) :
    m*(1+j*u)*(1+j*v)/(1+j*m*u*v)-m*(1+j*(u+v)) =
      m*u*v*(j^2-j*m*(1+j*(u+v)))/(1+j*m*u*v) := by
  apply (eq_div_iff h).mpr
  rw [sub_mul,div_mul_cancel₀ _ h]
  ring

/-- Information of the candidate normalized score in first-ratio and
combined inverse-margin coordinates. The orthogonal mean displacement
is z + sign*m^2*c, not the first-ratio displacement z. -/
theorem information_projection {m : ℝ} (hm : 0<m) (sign z c : ℝ) :
    Var[fun k : ℕ ↦ z*C1 m k/m+sign*c*dispersionScore m k;
      poissonMeasure (Real.toNNReal m)] =
      m⁻¹*(z+sign*m^2*c)^2+(m^2/2)*(sign*c)^2 := by
  let t : EuclideanSpace ℝ (Fin 2) := !₂[z+sign*m^2*c,sign*c]
  have H := Face.NBinom.score_variance hm t
  rw [Face.NBinom.information_inner] at H
  have he (k : ℕ) : z*C1 m k/m+sign*c*dispersionScore m k =
      ⟪Face.NBinom.score m k,t⟫_ℝ := by
    rw [Face.NBinom.score_projection hm]
    change z*C1 m k/m+sign*c*dispersionScore m k =
      (sign*c/2)*(k:ℝ)^2+
        (m⁻¹*(z+sign*m^2*c)-(m+1/2)*(sign*c))*k+
        (m^2*(sign*c)/2-(z+sign*m^2*c))
    unfold C1 dispersionScore
    field_simp [hm.ne']
    ring
  simp_rw [he]
  convert H using 1
  change _ = m⁻¹*((z+sign*m^2*c)*(z+sign*m^2*c))+(m^2/2)*((sign*c)*(sign*c))
  ring

#print axioms information_projection
#print axioms dispersion_centered
#print axioms centered_score_unique
#print axioms hyper_step_difference
#print axioms bnbinom_step_difference

end Asymptotics.Disc2PoissonScores
end
