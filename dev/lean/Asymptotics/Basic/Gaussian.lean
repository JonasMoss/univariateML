module

public import Asymptotics.Basic.Limit
public import Mathlib.Analysis.CStarAlgebra.Matrix
public import Mathlib.Probability.Distributions.Gaussian.Multivariate

import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-! # Gaussian limit for the inverse-information score -/

public section

open Filter MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix

namespace Asymptotics

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "operator" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

theorem information_inner_comm {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.IsHermitian)
    (x y : E) : ⟪operator J x, y⟫ = ⟪x, operator J y⟫ := by
  rw [← ContinuousLinearMap.adjoint_inner_left, ← ContinuousLinearMap.star_eq_adjoint,
    ← map_star]
  rw [show star J = J from hJ.eq]

/-- The score at the truth has zero mean and information covariance. -/
structure ScoreMoments (ν : Measure X) (score : X → E)
    (J : Matrix (Fin d) (Fin d) ℝ) : Prop where
  posDef : J.PosDef
  measurable_score : Measurable score
  square_integrable : ∀ t : E, MemLp (fun x ↦ ⟪score x, t⟫) 2 ν
  centered : ∀ t : E, (∫ x, ⟪score x, t⟫ ∂ν) = 0
  variance : ∀ t : E, Var[fun x ↦ ⟪score x, t⟫; ν] = ⟪operator J t, t⟫

theorem ScoreMoments.inverse_information_clt {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : ScoreMoments ν score J) (sample : IIDSample P ν) :
    TendstoInDistribution
      (fun n ω ↦ operator J⁻¹ (normalizedScore sample score n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 J⁻¹) := by
  have hinv := Matrix.posDef_inv_iff.mpr H.posDef
  have hmid (x : E) : operator J (operator J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit), map_one]
    rfl
  let Q := multivariateGaussian (0 : E) J⁻¹
  let v : X → E := fun x ↦ operator J⁻¹ (score x)
  have hv : Measurable v := (operator J⁻¹).continuous.measurable.comp H.measurable_score
  have hproj (x : X) (t : E) : ⟪v x, t⟫ = ⟪score x, operator J⁻¹ t⟫ :=
    information_inner_comm hinv.isHermitian _ _
  have hvar (t : E) : Var[fun x ↦ ⟪v x, t⟫; ν] = ⟪operator J⁻¹ t, t⟫ := by
    simp_rw [hproj]
    rw [H.variance, hmid, real_inner_comm t]
  have hZmean (t : E) : (∫ x, ⟪(id : E → E) x, t⟫ ∂Q) = 0 := by
    have he : (fun x : E ↦ ⟪id x, t⟫) = (innerSL ℝ t : E → ℝ) :=
      funext fun x ↦ real_inner_comm t x
    rw [he]
    calc
      _ = innerSL ℝ t (∫ x : E, id x ∂Q) :=
        (innerSL ℝ t).integral_comp_comm (φ := id) IsGaussian.integrable_id
      _ = 0 := by rw [integral_id_multivariateGaussian']; exact map_zero _
  have hZvar (t : E) : Var[fun x ↦ ⟪(id : E → E) x, t⟫; Q] = ⟪operator J⁻¹ t, t⟫ := by
    have hi : MemLp (id : E → E) 2 Q := IsGaussian.memLp_two_id
    have he : (fun x : E ↦ ⟪id x, t⟫) = (fun x : E ↦ ⟪t, x⟫) :=
      funext fun x ↦ real_inner_comm t x
    rw [he]
    rw [← covarianceBilin_self hi, covarianceBilin_multivariateGaussian hinv.posSemidef,
      ← inner_toEuclideanCLM]
    exact real_inner_comm _ _
  have hclt := iid_vector_clt (X := fun n ω ↦ v (sample.obs n ω)) (Z := id) (Q := Q)
    (sample.independent.comp (fun _ ↦ v) (fun _ ↦ hv))
    (fun n ↦ (sample.identDistrib n 0).comp hv)
    IsGaussian.hasGaussianLaw_id
    (fun t ↦ by
      simp_rw [hproj]
      exact (sample.law 0).memLp_comp (H.square_integrable _))
    (fun t ↦ by
      simp_rw [hproj]
      exact ((sample.law 0).integral_comp (H.square_integrable _).aestronglyMeasurable).trans
        (H.centered _))
    hZmean
    (fun t ↦ by
      rw [hZvar t, ← hvar t]
      have hm : Measurable (fun x ↦ ⟪v x, t⟫) := by fun_prop
      have hmeas : AEMeasurable (fun ω ↦ ⟪v (sample.obs 0 ω), t⟫) P :=
        hm.comp_aemeasurable (sample.law 0).aemeasurable
      rw [← covariance_self hmeas,
        (sample.law 0).covariance_fun_comp hm.aemeasurable hm.aemeasurable,
        covariance_self hm.aemeasurable])
  exact hclt.congr (fun n ↦ ae_of_all P fun ω ↦ by
      simp [normalizedScore, v, map_smul, map_sum]) (ae_of_all Q fun _ ↦ rfl)

/-- A local limit stated with `J.symm`, where `J` is the information
operator, becomes efficiency: the score moments supply the
inverse-information CLT, and `J.symm` is rewritten as `operator I⁻¹`. -/
theorem ScoreMoments.efficient_of_symm {score : X → E} {I : Matrix (Fin d) (Fin d) ℝ}
    (moments : ScoreMoments ν score I) {J : E ≃L[ℝ] E} (hI : (J : E →L[ℝ] E) = operator I)
    (sample : IIDSample P ν) {est : ℕ → Ω → E} {θ : E}
    (hlim : TendstoInDistribution (fun n ω ↦ J.symm (normalizedScore sample score n ω))
        atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) →
      TendstoInMeasure P (fun n ω ↦ rootNError est θ n ω -
        J.symm (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧ Consistent P est θ ∧
      TendstoInDistribution (rootNError est θ) atTop id (fun _ ↦ P)
        (multivariateGaussian 0 I⁻¹)) :
    TendstoInMeasure P (fun n ω ↦ rootNError est θ n ω -
      operator I⁻¹ (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
    Consistent P est θ ∧ Efficient P est θ I := by
  have hInv (x : E) : J.symm x = operator I⁻¹ x := by
    apply J.injective
    rw [J.apply_symm_apply]
    change x = (J : E →L[ℝ] E) (operator I⁻¹ x)
    rw [hI, ← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp moments.posDef.isUnit), map_one]
    rfl
  obtain ⟨he, hc, hl⟩ := hlim (by simpa only [hInv] using moments.inverse_information_clt sample)
  exact ⟨by simpa only [hInv] using he, hc, moments.posDef, hl⟩

/-- Inner products with a centered multivariate Gaussian vector are Gaussian
with variance `a ⬝ᵥ S *ᵥ a`. -/
theorem multivariateGaussian_map_inner {ι : Type*} [Fintype ι] [DecidableEq ι]
    {S : Matrix ι ι ℝ} (hS : S.PosSemidef) (a : EuclideanSpace ℝ ι) :
    (multivariateGaussian 0 S).map (fun x ↦ ⟪x, a⟫) =
      gaussianReal 0 (WithLp.ofLp a ⬝ᵥ S *ᵥ WithLp.ofLp a).toNNReal := by
  let Q := multivariateGaussian (0 : EuclideanSpace ℝ ι) S
  let L : EuclideanSpace ℝ ι →L[ℝ] ℝ := innerSL ℝ a
  have hL (x : EuclideanSpace ℝ ι) : L x = ⟪x, a⟫ := by
    rw [show L x = ⟪a, x⟫ from rfl, real_inner_comm]
  have hG : HasGaussianLaw (fun x ↦ ⟪x, a⟫) Q := by
    rw [← funext hL]
    exact (IsGaussian.hasGaussianLaw_id (μ := Q)).map L
  have hmean : (∫ x, ⟪x, a⟫ ∂Q) = 0 := by
    simp_rw [← hL]
    have hh := L.integral_comp_comm (IsGaussian.integrable_id (μ := Q))
    change (∫ x, L x ∂Q) = _ at hh
    rw [hh]
    simp [Q]
  have hv : Var[fun x ↦ ⟪x, a⟫; Q] = WithLp.ofLp a ⬝ᵥ S *ᵥ WithLp.ofLp a := by
    rw [show (fun x ↦ ⟪x, a⟫) = (fun x ↦ ⟪a, x⟫) from funext fun x ↦ real_inner_comm _ _,
      ← covarianceBilin_self (IsGaussian.memLp_id Q 2 (by norm_num)) a,
      covarianceBilin_multivariateGaussian hS]
  change Q.map (fun x ↦ ⟪x, a⟫) = _
  rw [hG.map_eq_gaussianReal, hmean, hv]

end Asymptotics

end
