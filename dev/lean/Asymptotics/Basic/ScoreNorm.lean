module

public import Asymptotics.Basic.ScoreCovariance
import Mathlib.MeasureTheory.SpecificCodomains.WithLp

set_option linter.style.header false

/-! # Vector moments of a finite-dimensional score

Testing the scalar projection hypotheses on the coordinate vectors gives
square integrability of the score vector and identifies its mean.

## Deviations

Square integrability needs no finiteness assumption on the measure.
The vector mean statement is for finite measures.
-/

public section

open MeasureTheory RealInnerProductSpace

namespace Asymptotics

variable {d : ℕ} {X : Type*} [MeasurableSpace X] {μ : Measure X}
  {score : X → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}

theorem ScoreMoments.memLp (H : ScoreMoments μ score J) : MemLp score 2 μ := by
  apply memLp_piLp_iff.mpr
  intro i
  simpa [EuclideanSpace.inner_single_right] using H.square_integrable (EuclideanSpace.single i 1)

theorem ScoreMoments.integral_eq_zero [IsFiniteMeasure μ] (H : ScoreMoments μ score J) :
    (∫ x, score x ∂μ) = 0 := by
  apply ext_inner_right ℝ
  intro v
  rw [inner_zero_left, real_inner_comm, ← integral_inner (H.memLp.integrable (by norm_num))]
  simpa only [real_inner_comm v] using H.centered v

end Asymptotics
