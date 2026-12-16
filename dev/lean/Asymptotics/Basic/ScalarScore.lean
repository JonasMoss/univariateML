module

public import Asymptotics.Basic.ScoreCovariance

set_option linter.style.header false

/-!
# Scalar scores in one Euclidean coordinate

A centered real score with positive finite second moment satisfies the
vector score hypotheses after embedding it in one coordinate.

## Deviations

Positivity is needed because the vector interface requires a positive
definite covariance matrix.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory
open scoped InnerProductSpace

namespace Asymptotics

variable {X : Type*}

/-- Embed a scalar score in a one-dimensional Euclidean space. -/
noncomputable def scalarScore (f : X → ℝ) (x : X) : EuclideanSpace ℝ (Fin 1) :=
  WithLp.toLp 2 fun _ ↦ f x

/-- The one-by-one matrix of scalar information. -/
noncomputable def scalarInfo (I : ℝ) : Matrix (Fin 1) (Fin 1) ℝ :=
  Matrix.diagonal fun _ ↦ I

theorem ScoreMoments.of_scalar [MeasurableSpace X] {μ : Measure X} [IsProbabilityMeasure μ]
    {f : X → ℝ} {I : ℝ} (hp : 0 < I)
    (h : Measurable f ∧ (∫ x, f x ∂μ) = 0 ∧ (∫ x, f x ^ 2 ∂μ) = I) :
    ScoreMoments μ (scalarScore f) (scalarInfo I) := by
  obtain ⟨hm, hc, hI⟩ := h
  have hi : MemLp f 2 μ := (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr
    (Integrable.of_integral_ne_zero (hI.trans_ne hp.ne'))
  have he (x : X) (v : EuclideanSpace ℝ (Fin 1)) :
      ⟪scalarScore f x, v⟫_ℝ = f x * v 0 := by
    simp [scalarScore, PiLp.inner_apply, mul_comm]
  have hv (v : EuclideanSpace ℝ (Fin 1)) :
      MemLp (fun x ↦ ⟪scalarScore f x, v⟫_ℝ) 2 μ := by
    simp only [he]
    exact hi.mul_const (v 0)
  have hcov : scoreCovariance μ (scalarScore f) = scalarInfo I := by
    ext i j
    rw [Subsingleton.elim i j, scalarInfo, Matrix.diagonal_apply_eq]
    change covariance f f μ = I
    rw [covariance_eq_sub hi hi, hc, zero_mul, sub_zero]
    simpa only [sq, Pi.mul_apply] using hI
  refine ⟨Matrix.posDef_diagonal_iff.mpr (fun _ ↦ hp), ?_, hv, ?_, ?_⟩
  · exact (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp (Measurable.of_eval fun _ ↦ hm)
  · intro v
    simp only [he, integral_mul_const, hc, zero_mul]
  · rw [← hcov]
    exact scoreCovariance_variance hv

end Asymptotics

end
