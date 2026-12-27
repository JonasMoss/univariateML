module

public import Asymptotics.Families.FKMLPivotWeak
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Information and limiting variance for a free FKML fast shape

## Deviations
Issue #114. The slow shape is fixed and the fast shape is interior.
The flag is false for free location and true for free scale. The matrix
identities are algebraic. The variance identities use the mixed regime
and concern the Gaussian component of the joint limit.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

/-- When location varies, the endpoint constraint leaves the fast-shape
coordinate of the mixed information matrix. -/
theorem pivotInfo_false (t r : ℝ) : pivotInfo false t r = info t r 1 1 := by
  rw [pivotInfo, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [pivotVector, Matrix.mulVec, dotProduct, Fin.sum_univ_succ]

/-- When scale varies, its log derivative along the endpoint constraint
is the reciprocal of the fast shape. -/
theorem pivotInfo_true (t r : ℝ) :
    pivotInfo true t r = info t r 1 1 + 2 * info t r 0 1 / t + info t r 0 0 / t ^ 2 := by
  have hs : info t r 1 0 = info t r 0 1 := covariance_comm _ _
  rw [pivotInfo, real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [pivotVector, Matrix.mulVec, dotProduct, Fin.sum_univ_succ, hs]
  ring

variable {t r : ℝ}

theorem pivotInfo_false_integral (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    pivotInfo false t r =
      ∫ p, (leftScore t r p - locationScore t r p / t ^ 2) ^ 2 ∂unitLaw := by
  simp_rw [pivotInfo_eq false ht hr, pivotScore_false]

theorem pivotInfo_true_integral (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    pivotInfo true t r =
      ∫ p, (leftScore t r p + scaleScore t r p / t) ^ 2 ∂unitLaw := by
  simp_rw [pivotInfo_eq true ht hr, pivotScore_true (show 0 < t by linarith [ht.1])]

/-- Gaussian variance of the root-n fast shape with free location. -/
theorem pivotVariance_false (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Var[id; gaussianReal 0 ((pivotInfo false t r)⁻¹).toNNReal] =
      (∫ p, (leftScore t r p - locationScore t r p / t ^ 2) ^ 2 ∂unitLaw)⁻¹ := by
  rw [variance_id_gaussianReal,
    Real.coe_toNNReal _ (inv_nonneg.mpr (pivotInfo_pos false ht hr).le),
    pivotInfo_false_integral ht hr]

/-- Gaussian variance of the root-n fast shape with free scale. -/
theorem pivotVariance_true (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Var[id; gaussianReal 0 ((pivotInfo true t r)⁻¹).toNNReal] =
      (∫ p, (leftScore t r p + scaleScore t r p / t) ^ 2 ∂unitLaw)⁻¹ := by
  rw [variance_id_gaussianReal,
    Real.coe_toNNReal _ (inv_nonneg.mpr (pivotInfo_pos true ht hr).le),
    pivotInfo_true_integral ht hr]

end Asymptotics.FKMLMixed
