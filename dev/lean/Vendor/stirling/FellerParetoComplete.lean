module

public import UnivariateML.Generic.DigammaSector
public import UnivariateML.Family.FellerParetoFinite

set_option linter.style.header false

/-!
# Held-threshold Feller–Pareto existence criterion

The isolated Stirling proof supplies the last two analytic inputs.
The bound on components is existential. The result includes exact ties
with the greatest escaping height.
-/

@[expose] public section

namespace UnivariateML.FellerParetoComponents

open Set GB4Failure GB4FellerPareto

/-- No height cutoff is needed to obtain a finite number of components. -/
theorem finite_components {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) (hneq : ∃ i j, x i ≠ x j) :
    (connectedComponentIn (stationary x threshold) '' stationary x threshold).Finite :=
  FellerParetoChart.finite_of_stirling DigammaSector.evenBound
    DigammaSector.differentiableAt_U hn hx hneq

/-- A nonconstant sample has a finite MLE exactly when some component
height reaches or exceeds the greatest escaping height. -/
theorem finite_component_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
    (hx : ∀ i, threshold < x i) :
    let F := physicalObjective x threshold
    let S := stationary x threshold
    ((∀ i, x i = x ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < F z) ∧
    ((∃ i j, x i ≠ x j) →
      (connectedComponentIn S '' S).Finite ∧
      (∀ z ∈ S, F '' connectedComponentIn S z = {F z}) ∧
      ∃ B, GB4Criterion.GreatestFaceHeight (logExcess x threshold) (B + jacobian x threshold) ∧
        ((∃ z ∈ Domain, IsMaxOn F Domain z) ↔
          ∃ z ∈ S, ∃ v ≥ B, F '' connectedComponentIn S z = {v})) := by
  obtain ⟨hc, he⟩ := min_component_criterion hn x threshold hx
  exact ⟨hc, fun h ↦ ⟨finite_components hn x threshold hx h,
    fun _ hz ↦ component_height hn x threshold hx hz, he h⟩⟩

end UnivariateML.FellerParetoComponents
