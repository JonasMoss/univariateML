module

public import Asymptotics.Families.GenBetaRidgeBlockEvent

set_option linter.style.header false

/-! # Signed hits on a translated Gaussian subgrid

Translation in log time and simultaneous sign reversal preserve the law
of a finite block. Subgrids may be empty or contain repeated points.

## Deviations

The sign must be common to the subgrid.
-/

public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {J K : Type*}

theorem hit_measurable [Countable K] (f : K → J) (σ u : ℝ) :
    MeasurableSet (hit f σ u) := by
  rw [hit, Set.ofPred_exists]
  exact MeasurableSet.iUnion fun j ↦ measurableSet_lt measurable_const (by fun_prop)

theorem hit_prob [Fintype J] [Fintype K] (t : J → ℝ) (f : K → J)
    {σ : ℝ} (hs : |σ| = 1) (u c : ℝ) :
    (blockLaw t).real (hit f σ u) =
      (blockLaw (fun j ↦ t (f j) - c)).real {x | ∃ j, u < x j} := by
  have h : HasLaw (fun x j ↦ x (f j)) (blockLaw (fun j ↦ t (f j) - c)) (blockLaw t) :=
    grid_translate f c (by simp)
  have hl : HasLaw (fun x j ↦ σ * x (f j)) (blockLaw (fun j ↦ t (f j) - c)) (blockLaw t) := by
    rcases (abs_eq zero_le_one).mp hs with rfl | rfl
    · simpa only [one_mul] using h
    · simpa only [neg_one_mul] using h.fun_comp (grid_negative (fun j ↦ exp (t j)))
  apply hl.measureReal_eq (p := fun x ↦ ∃ j, u < x j)
  rw [Set.ofPred_exists]
  exact MeasurableSet.iUnion fun j ↦ measurableSet_lt measurable_const (measurable_pi_apply j)

end Asymptotics.GenBetaRidge
end
