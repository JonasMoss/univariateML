module

public import Asymptotics.Families.SgedThinLaw

set_option linter.style.header false

/-! # Splitting a row of order statistics

Keep the first k+1 left distances and express the remaining right
distances in units of the length beyond that prefix.

## Deviations

Distances are multiplied by the original row size. Both sequences
are padded with zeros.
-/

@[expose] public section
open MeasureTheory
namespace Asymptotics.SgedThin

noncomputable def front (k : ℕ) (x : ℕ → ℝ) (i : ℕ) := if i ≤ k then x i else 0

noncomputable def back (k n : ℕ) (x : ℕ → ℝ) (i : ℕ) :=
  if i + k + 1 < n then ((n : ℝ) - x (n - 1 - i)) / (1 - x k / n) else 0

theorem front_measurable (k : ℕ) : Measurable (front k) := by
  apply Measurable.of_eval
  intro i
  by_cases h : i ≤ k <;> simp only [front,h,↓reduceIte] <;> fun_prop

theorem back_measurable (k n : ℕ) : Measurable (back k n) := by
  apply Measurable.of_eval
  intro i
  by_cases h : i + k + 1 < n <;> simp only [back,h,↓reduceIte] <;> fun_prop

end Asymptotics.SgedThin
