module

public import Asymptotics.Chaining.SumModulus
import all Asymptotics.Chaining.SumModulus

set_option linter.style.header false

/-! # Fourth moments of finite iid sums on the ridge

Use the exact independent-sum identity before normalizing the scan.
Retaining the second moment separately avoids replacing its square
by the potentially much larger fourth moment of a single observation.

## Deviations

The observation function is measurable, centered and has a finite fourth
moment. It need not come from a particular density family.
-/

public section
open MeasureTheory
namespace Asymptotics.GenBetaRidge

variable {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

theorem iid_fourth_eq (s : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (h4 : MemLp f 4 ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ ω, (∑ i : Fin n, f (s.obs i ω)) ^ 4 ∂P) =
      n * (∫ x, f x ^ 4 ∂ν) + 3 * n * (n - 1 : ℝ) * (∫ x, f x ^ 2 ∂ν) ^ 2 := by
  have hsum (ω : Ω) : (∑ i : Fin n, f (s.obs i ω)) = ∑ i ∈ Finset.range n, f (s.obs i ω) :=
    Fin.sum_univ_eq_sum_range (fun i ↦ f (s.obs i ω)) n
  simp_rw [hsum]
  exact Chaining.fourth s hf h4 hm n

theorem iid_fourth_le (s : IIDSample P ν) {f : X → ℝ} (hf : Measurable f)
    (h4 : MemLp f 4 ν) (hm : ∫ x, f x ∂ν = 0) (n : ℕ) :
    (∫ ω, (∑ i : Fin n, f (s.obs i ω)) ^ 4 ∂P) ≤
      n * (∫ x, f x ^ 4 ∂ν) + 3 * (n : ℝ) ^ 2 * (∫ x, f x ^ 2 ∂ν) ^ 2 := by
  rw [iid_fourth_eq s hf h4 hm n]
  exact add_le_add le_rfl (mul_le_mul_of_nonneg_right
    (by linarith [Nat.cast_nonneg (α := ℝ) n]) (sq_nonneg _))

end Asymptotics.GenBetaRidge
end
