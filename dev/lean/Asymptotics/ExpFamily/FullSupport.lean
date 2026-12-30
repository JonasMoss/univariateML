module

public import Asymptotics.ExpFamily.Basic
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

/-!
# Minimality from pointwise separation of projections

## Deviations

This sufficient criterion uses continuity of the statistic and a base measure
positive on nonempty open sets. The discrete topology handles counting measure.
-/

public section

open InnerProductSpace MeasureTheory ProbabilityTheory RealInnerProductSpace

namespace Asymptotics.ExpFamily.Model

variable {X : Type*} [MeasurableSpace X] [TopologicalSpace X] {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem minimalOfFullSupport (F : Model X d) (hs : F.base.IsOpenPosMeasure)
    (hc : Continuous F.statistic)
    (hsep : ∀ h : V, (∀ x y : X, F.projection h x = F.projection h y) → h = 0)
    {p : V} (hp : p ∈ F.domain) : F.MinimalAt p := by
  have hprob := F.isProbabilityMeasure_law hp
  let _ := hs
  have hac : F.base ≪ F.law p := by
    unfold law
    refine withDensity_absolutelyContinuous' ?_
      (ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne')
    have hi : Measurable (F.projection p) :=
      (continuous_iff_continuousAt.mpr fun _ ↦
        continuousAt_id.inner continuousAt_const).measurable.comp
        F.measurable_statistic
    exact ((hi.sub_const _).exp.ennreal_ofReal).aemeasurable
  apply Matrix.posDef_iff_dotProduct_mulVec.mpr
  constructor
  · change (F.information p).IsHermitian
    rw [Matrix.isHermitian_iff_isSelfAdjoint]
    unfold IsSelfAdjoint
    apply (Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)).injective
    change op (star (F.information p)) = op (F.information p)
    rw [map_star]
    unfold information
    rw [StarAlgEquiv.apply_symm_apply,
      ContinuousLinearMap.star_eq_adjoint]
    apply ContinuousLinearMap.ext
    intro x
    apply ext_inner_right ℝ
    intro y
    simp only [ContinuousLinearMap.adjoint_inner_left, continuousLinearMapOfBilin_apply]
    rw [real_inner_comm]
    simp only [continuousLinearMapOfBilin_apply]
    exact covarianceBilin_comm _ _
  · intro x hx
    let h : V := WithLp.toLp 2 x
    have hne : h ≠ 0 := fun hz ↦ hx (congrArg WithLp.ofLp hz)
    have hv : 0 < Var[F.projection h; F.law p] := by
      apply lt_of_le_of_ne (variance_nonneg _ _)
      intro hz
      have hae := ae_eq_integral_of_variance_eq_zero
        (F.directional_partition_moments hp h).1 hz.symm
      have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
        (show Continuous (F.projection h) from hc.inner continuous_const) continuous_const
      apply hne
      apply hsep
      intro a b
      exact (congrFun he a).trans (congrFun he b).symm
    rw [← F.information_form hp h, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [h] using hv

end Asymptotics.ExpFamily.Model
