module

public import Asymptotics.Basic.Gaussian
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-!
# Recovering score moments from scalar projections

The coordinate covariance matrix represents all projected variances.
For a centered score, it is positive definite when only the zero direction
has an almost surely vanishing projection.

## Deviations

The rank condition is relative to the sampling law, which may have
discrete or restricted support.
-/

@[expose] public section

open Filter MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped InnerProductSpace

namespace Asymptotics

variable {d : ℕ} {X : Type*} [MeasurableSpace X]

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)

/-- The covariance of the score in the reported coordinates. -/
noncomputable def scoreCovariance (ν : Measure X) (g : X → E) : Matrix (Fin d) (Fin d) ℝ :=
  fun i j ↦ covariance (fun x ↦ g x i) (fun x ↦ g x j) ν

variable {ν : Measure X} [IsProbabilityMeasure ν] {g : X → EuclideanSpace ℝ (Fin d)}

theorem scoreCovariance_variance (hi : ∀ v : E, MemLp (fun x ↦ ⟪g x, v⟫_ℝ) 2 ν) (v : E) :
    Var[fun x ↦ ⟪g x, v⟫_ℝ; ν] = ⟪op (scoreCovariance ν g) v, v⟫_ℝ := by
  have h (i : Fin d) : MemLp (fun x ↦ g x i) 2 ν := by
    simpa [EuclideanSpace.inner_single_right] using hi (EuclideanSpace.single i 1)
  rw [← covariance_self (hi v).aemeasurable,
    real_inner_comm v (op (scoreCovariance ν g) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  change covariance (fun x ↦ ∑ i : Fin d, g x i * v i)
    (fun x ↦ ∑ j : Fin d, g x j * v j) ν = _
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, scoreCovariance]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem ScoreMoments.of_projections (hm : Measurable g)
    (hi : ∀ v : E, MemLp (fun x ↦ ⟪g x, v⟫_ℝ) 2 ν)
    (hc : ∀ v : E, (∫ x, ⟪g x, v⟫_ℝ ∂ν) = 0)
    (hr : ∀ v : E, (∀ᵐ x ∂ν, ⟪g x, v⟫_ℝ = 0) → v = 0) :
    ScoreMoments ν g (scoreCovariance ν g) := by
  refine ⟨?_, hm, hi, hc, scoreCovariance_variance hi⟩
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, scoreCovariance, covariance_comm]
  intro x hx
  let v : E := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪g y, v⟫_ℝ; ν] by
    rw [scoreCovariance_variance hi, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (hi v) hzero
  rw [hc v] at hae
  exact hx (congrArg WithLp.ofLp (hr v hae))

/-- The untransformed score CLT, including when the eventual likelihood
decision is a projection rather than inverse-information multiplication. -/
theorem ScoreMoments.clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ : Measure X} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : ScoreMoments μ score J) (sample : IIDSample P μ) :
    TendstoInDistribution (normalizedScore sample score) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 J) := by
  let Q := multivariateGaussian (0 : E) J
  have hZmean (t : E) : (∫ x, ⟪(id : E → E) x, t⟫ ∂Q) = 0 := by
    have he : (fun x : E ↦ ⟪id x, t⟫) = (innerSL ℝ t : E → ℝ) :=
      funext fun x ↦ real_inner_comm t x
    rw [he]
    calc
      _ = innerSL ℝ t (∫ x : E, id x ∂Q) :=
        (innerSL ℝ t).integral_comp_comm (φ := id) IsGaussian.integrable_id
      _ = 0 := by rw [integral_id_multivariateGaussian']; exact map_zero _
  have hZvar (t : E) : Var[fun x ↦ ⟪(id : E → E) x, t⟫; Q] = ⟪op J t, t⟫ := by
    have hi : MemLp (id : E → E) 2 Q := IsGaussian.memLp_two_id
    have he : (fun x : E ↦ ⟪id x, t⟫) = (fun x : E ↦ ⟪t, x⟫) :=
      funext fun x ↦ real_inner_comm t x
    rw [he, ← covarianceBilin_self hi,
      covarianceBilin_multivariateGaussian H.posDef.posSemidef,
      ← Matrix.inner_toEuclideanCLM]
    exact real_inner_comm _ _
  refine iid_vector_clt (X := fun n ω ↦ score (sample.obs n ω)) (Z := id) (Q := Q)
    (sample.independent.comp (fun _ ↦ score) (fun _ ↦ H.measurable_score))
    (fun n ↦ (sample.identDistrib n 0).comp H.measurable_score)
    IsGaussian.hasGaussianLaw_id
    (fun t ↦ (sample.law 0).memLp_comp (H.square_integrable t))
    (fun t ↦ ((sample.law 0).integral_comp (H.square_integrable t).aestronglyMeasurable).trans
      (H.centered t))
    hZmean (fun t ↦ ?_)
  rw [hZvar t, ← H.variance t]
  have hm : Measurable (fun x : X ↦ ⟪score x, t⟫) :=
    (continuous_id.inner continuous_const).measurable.comp H.measurable_score
  have hmeas : AEMeasurable (fun ω ↦ ⟪score (sample.obs 0 ω), t⟫) P :=
    hm.comp_aemeasurable (sample.law 0).aemeasurable
  rw [← covariance_self hmeas, (sample.law 0).covariance_fun_comp hm.aemeasurable hm.aemeasurable,
    covariance_self hm.aemeasurable]

end Asymptotics

end
