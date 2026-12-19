module

public import Asymptotics.Families.GenBetaGammaJoint
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Face.Halfspace
import all Asymptotics.Families.FaceHessianCommon

set_option linter.style.header false

/-! # Gaussian score projections at the generalized beta gamma face

The same score projection drives exact branch selection and the
positive-part quadratic gain. The formulas apply to either nuisance
space once its efficient direction has been chosen.

## Deviations

The upper shape must differ from one. The direction must have
strictly positive information.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped NNReal
namespace Asymptotics.GenBetaGamma
open GenBetaGammaScore (V score information scoreMoments)
open Face

variable {q r : ℝ}
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)
local notation "Q" => multivariateGaussian 0 (information q r)

theorem axis_coordinate (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) (w : V) :
    HasLaw (fun z : V ↦ ⟪z, w⟫) (gaussianReal 0 ⟪J w, w⟫.toNNReal) Q := by
  rw [real_inner_comm w (J w), show (fun z : V ↦ ⟪z, w⟫) = fun z ↦ ⟪w,z⟫ from
    funext fun _ ↦ real_inner_comm _ _]
  exact gaussian_information_coordinate (scoreMoments hq hr h₁).posDef.posSemidef w

theorem axis_nonzero (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    {w : V} (hw : 0 < ⟪J w, w⟫) : ∀ᵐ z ∂Q, ⟪z, w⟫ ≠ 0 := by
  have hn := axis_coordinate hq hr h₁ w
  let _ := nullSingletonClass_gaussianReal (μ := 0) (Real.toNNReal_pos.mpr hw).ne'
  have he : gaussianReal 0 ⟪J w, w⟫.toNNReal {0} = 0 := measure_singleton _
  rw [← hn.map_eq, Measure.map_apply_of_aemeasurable hn.aemeasurable
    (measurableSet_singleton _)] at he
  simpa only [ae_iff, ne_eq, not_not] using! he

theorem axis_gain (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    {w : V} (hw : 0 < ⟪J w, w⟫) :
    HasLaw (fun z : V ↦ (max 0 ⟪z, w⟫)^2 / ⟪J w, w⟫) FaceHessianCommon.chiBarLaw Q := by
  rw [FaceHessianCommon.chiBarLaw, ← gaussian_positive_square]
  have hpos : 0 < ⟪w, J w⟫ := by rwa [real_inner_comm]
  have hn := gaussian_standardized_coordinate (scoreMoments hq hr h₁).posDef.posSemidef hpos
  have h := HasLaw.comp (Y := fun x : ℝ ↦ (max 0 x)^2)
    ⟨(show Measurable (fun x : ℝ ↦ (max 0 x)^2) by fun_prop).aemeasurable, rfl⟩ hn
  apply h.congr
  exact ae_of_all Q fun z ↦ by
    change (max 0 ⟪z, w⟫)^2 / ⟪J w, w⟫ = (max 0 (⟪w,z⟫ / √⟪w,J w⟫))^2
    rw [real_inner_comm z w, real_inner_comm (J w) w]
    have hs := Real.sqrt_pos.mpr hw
    rw [show max 0 (⟪z, w⟫ / √⟪J w, w⟫) = max 0 ⟪z, w⟫ / √⟪J w, w⟫ by
      rcases le_total ⟪z, w⟫ 0 with hz | hz
      · rw [max_eq_left hz, max_eq_left (div_nonpos_of_nonpos_of_nonneg hz hs.le), zero_div]
      · rw [max_eq_right hz, max_eq_right (div_nonneg hz hs.le)]]
    rw [div_pow, Real.sq_sqrt hw.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem axis_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    {w : V} (hw : 0 < ⟪J w, w⟫) (s : IIDSample P (gammaMeasure q r)) :
    ∃ v : ℝ≥0, v ≠ 0 ∧ TendstoInDistribution (fun n ω ↦ ⟪normalizedScore s (score q r) n ω, w⟫)
      atTop id (fun _ ↦ P) (gaussianReal 0 v) := by
  have hn := axis_coordinate hq hr h₁ w
  have ht := ((scoreMoments hq hr h₁).clt s).continuous_comp
    (show Continuous (fun z : V ↦ ⟪z, w⟫) by fun_prop)
  refine ⟨⟪J w, w⟫.toNNReal, (Real.toNNReal_pos.mpr hw).ne', ht.forall_aemeasurable,
    aemeasurable_id, ?_⟩
  simpa only [Function.comp_def, id_eq, hn.map_eq, Measure.map_id] using! ht.tendsto

end Asymptotics.GenBetaGamma
end
