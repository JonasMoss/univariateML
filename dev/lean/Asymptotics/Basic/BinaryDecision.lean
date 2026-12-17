module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
import Mathlib.MeasureTheory.Measure.Portmanteau

set_option linter.style.header false

/-! # Probabilities of exact decisions

A fixed threshold between zero and one is a continuity set for the
limiting binary report. This recovers the selection probability even
when the parameter itself has an atom on the decision boundary.

## Deviations

The convergence assumption is on the binary indicator.
-/

public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.BinaryDecision

variable {Ω Ξ : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ]
  {P : Measure Ω} [IsProbabilityMeasure P]

/-- Weak convergence of binary decisions determines the probability
of each decision even if the corresponding parameter has an atom. -/
theorem indicator_tendsto {μ : Measure Ξ} [IsProbabilityMeasure μ]
    (A : ℕ → Ω → Prop) (B : Ξ → Prop) [∀ n, DecidablePred (A n)] [DecidablePred B]
    (h : TendstoInDistribution (fun n ω ↦ if A n ω then (1 : ℝ) else 0)
      atTop (fun z ↦ if B z then (1 : ℝ) else 0) (fun _ ↦ P) μ) :
    Tendsto (fun n ↦ P {ω | A n ω}) atTop (𝓝 (μ {z | B z})) := by
  let I (z : Ξ) := if B z then (1 : ℝ) else 0
  have hnull : μ.map I (frontier (Ioi (1/2 : ℝ))) = 0 := by
    rw [frontier_Ioi, Measure.map_apply_of_aemeasurable h.aemeasurable_limit
      (measurableSet_singleton _)]
    rw [← measure_empty (μ := μ)]
    apply congrArg μ
    ext z
    change (if B z then (1 : ℝ) else 0) = 1 / 2 ↔ z ∈ (∅ : Set Ξ)
    split <;> norm_num
  have hp := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hnull
  simp only [ProbabilityMeasure.coe_mk] at hp
  have he : μ.map I (Ioi (1/2 : ℝ)) = μ {z | B z} := by
    rw [Measure.map_apply_of_aemeasurable h.aemeasurable_limit measurableSet_Ioi]
    apply congrArg μ
    ext z
    change 1 / 2 < (if B z then (1 : ℝ) else 0) ↔ B z
    split <;> norm_num <;> assumption
  change Tendsto _ _ (𝓝 (μ.map I (Ioi (1 / 2 : ℝ)))) at hp
  rw [he] at hp
  refine hp.congr fun n ↦ ?_
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) measurableSet_Ioi]
  apply congrArg P
  ext ω
  change 1 / 2 < (if A n ω then (1 : ℝ) else 0) ↔ A n ω
  split <;> norm_num <;> assumption

end Asymptotics.BinaryDecision
