module

public import Asymptotics.Families.SkewTSymResult
public import Asymptotics.Face.JointDecision

set_option linter.style.header false

/-! # The exact skew-normal decision jointly with the mixed-rate fit

The Gaussian coordinate deciding contact also determines the fitted
reciprocal degrees of freedom and the likelihood gain.

## Deviations

Both fits are measurable global choices with probability tending
to one. The indicator is one for exact skew-normal selection.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section

open ProbabilityTheory RealInnerProductSpace Chaining
open scoped ENNReal NNReal
open Twopiece3NormalDirect (V N)
open Supp3STSymmetric (efficientScore information scoreMoments)
open Singular.SkewNormal (truth score logDensity shellLikelihood)
local notation "G₀" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
open SkewNormalInterior (law)
open SkewTFace (Choice nullSet)
open Face
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) information
local notation "Q" => multivariateGaussian 0 information⁻¹

open Singular.SkewNormal (truthAt)
local notation "e" => EuclideanSpace.basisFun (Fin 4) ℝ 3

theorem tail_nonzero : ∀ᵐ z ∂Q, z 3 ≠ 0 := by
  have hm := scoreMoments.posDef
  let A := Matrix.toEuclideanCLM (𝕜 := ℝ) information⁻¹
  have hpos : 0 < ⟪e, A e⟫ := by
    unfold A
    rw [Matrix.inner_toEuclideanCLM]
    have hv : e ≠ 0 := by simp
    simpa using (Matrix.posDef_inv_iff.mpr hm).dotProduct_mulVec_pos
      (show WithLp.ofLp e ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hn := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr hm).posSemidef hpos
  let _ := nullSingletonClass_gaussianReal (μ := 0) (one_ne_zero : (1 : ℝ≥0) ≠ 0)
  have he : G₀ {0} = 0 := measure_singleton _
  rw [← hn.map_eq, Measure.map_apply_of_aemeasurable hn.aemeasurable
    (measurableSet_singleton _)] at he
  rw [ae_iff]
  refine measure_mono_null ?_ he
  intro z hz
  change ¬ z 3 ≠ 0 at hz
  change ⟪e, z⟫ / _ = 0
  rw [EuclideanSpace.basisFun_inner, not_not.mp hz, zero_div]

theorem selected_law {μ σ : ℝ} {s : IIDSample P (law (truthAt μ σ))} (hσ : 0 < σ)
    {m r : EstimatorSequence Ω V} (hm : Choice univ s m) (hr : Choice nullSet s r) :
    TendstoInDistribution (fun n ω ↦
      ((joint (standardSample hσ s) (standardFit μ σ m) (standardFit μ σ r) n ω,
        mixed (standardFit μ σ m) n ω, mixed (standardFit μ σ r) n ω),
        if m.estimate n ω 3 = 0 then (1 : ℝ) else 0)) atTop
      (fun z ↦ ((limitPair z, mixedLimit (clip z), mixedLimit (dropTail z)),
        if z 3 ≤ 0 then (1 : ℝ) else 0)) (fun _ ↦ P) Q := by
  have h := reported_law hσ hm hr
  have hz : ∀ z : V, J z 3 = 3 / 2 * z 3 := by
    intro z
    rw [← EuclideanSpace.basisFun_inner, Matrix.inner_toEuclideanCLM]
    simp [information, Matrix.mulVec, dotProduct, Fin.sum_univ_four]
  have he := (exact_selection (peeling _) (standard_choice hσ (Or.inl rfl) hm)).1
  have hs := joint_of_sign h (f := fun x ↦ x.1.1 3) (by fun_prop)
    (by
      filter_upwards [tail_nonzero] with z hn
      change J z 3 ≠ 0
      rw [hz]
      exact mul_ne_zero (by norm_num) hn)
    (A := fun n ω ↦ m.estimate n ω 3 = 0)
    (fun n ↦ measurableSet_eq_fun
      ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).measurable.comp
        (m.measurable_estimate n)) measurable_const)
    (by
      filter_upwards [he] with i hi
      rw [standard_last, decidingScore_last] at hi
      exact hi)
  have hle (z : V) : J z 3 ≤ 0 ↔ z 3 ≤ 0 := by rw [hz]; constructor <;> intro hu <;> linarith
  simpa only [limitPair, hle] using hs

end
end Asymptotics.SkewTSym
end
