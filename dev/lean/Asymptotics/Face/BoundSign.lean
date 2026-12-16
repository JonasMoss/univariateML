module

public import Asymptotics.Face.ExactSelection
import Asymptotics.Inference.Variance

set_option linter.style.header false

/-!
# Exact boundary selection from a perturbed score

A vanishing vector error can change the sign of the normal component
only near zero or on an event of vanishing probability. A nondegenerate
centered Gaussian limit therefore gives exact selection probability one half.

## Deviations

The event correspondence for the perturbed score is an input. The result
requires no measurability of the perturbation or independence from the fit.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped NNReal

namespace Asymptotics.Face

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- Replace the perturbed score by the original score in the selection
rule and compute the limiting probability of the exact boundary event. -/
theorem bound_sign {x b a : ℕ → Ω → E} {v : E} {t : ℝ≥0}
    (hb : TendstoInDistribution (fun n ω ↦ ⟪v, b n ω⟫) atTop id (fun _ ↦ P)
      (gaussianReal 0 t))
    (ht : t ≠ 0)
    (he : TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0))
    (hgood : Tendsto (fun n ↦ P {ω | ¬ (⟪v, x n ω⟫ = 0 ↔ ⟪v, a n ω⟫ ≤ 0)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (⟪v, x n ω⟫ = 0 ↔ ⟪v, b n ω⟫ ≤ 0)}) atTop (𝓝 0) ∧
    Tendsto (fun n ↦ P {ω | ⟪v, x n ω⟫ = 0}) atTop (𝓝 (1 / 2)) := by
  let := nullSingletonClass_gaussianReal (μ := 0) ht
  let B (n : ℕ) := {ω | ⟪v, x n ω⟫ = 0}
  let G (n : ℕ) := {ω | ⟪v, x n ω⟫ = 0 ↔ ⟪v, a n ω⟫ ≤ 0}
  have hr : TendstoInMeasure P (fun n ω ↦ ⟪v, a n ω⟫ - ⟪v, b n ω⟫) atTop (fun _ ↦ 0) := by
    simpa only [inner_sub_right, inner_zero_right] using
      consistent_map he (f := fun z ↦ ⟪v, z⟫) (by fun_prop)
  suffices h : Tendsto (fun n ↦ P {ω | ¬ (ω ∈ B n ↔ ⟪v, b n ω⟫ ≤ 0)}) atTop (𝓝 0) from
    ⟨h, ExactSelection.gaussian_probability ht hb (B := B) h⟩
  refine ExactSelection.bridge_of_remainder hb (measure_singleton _) hr (G := G) hgood ?_
  intro n ω hw h
  apply Iff.trans (show ω ∈ B n ↔ ⟪v, a n ω⟫ ≤ 0 from hw)
  rcases le_total 0 ⟪v, b n ω⟫ with hp | hn
  · rw [abs_of_nonneg hp] at h
    constructor <;> intro <;> linarith [abs_lt.mp h]
  · rw [abs_of_nonpos hn] at h
    constructor <;> intro <;> linarith [abs_lt.mp h]

end Asymptotics.Face
end
