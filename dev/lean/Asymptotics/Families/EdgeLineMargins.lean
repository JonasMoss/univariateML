module

public import Asymptotics.Families.EdgeMomentSlope

set_option linter.style.header false

/-! # Uniform slopes as trial shape varies

The scale and join bounds are needed throughout a common neighborhood
of the true shape, to compare a selected trial to a hard competitor
with the same shape.

## Deviations

The neighborhoods and slopes can depend on the true shape.
The probabilities are outer probabilities.
-/

@[expose] public section

open MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def LineScaleFlat (s : IIDSample P ν) (φ : ℝ → ℝ → ℝ) (v : ℝ) : Prop :=
  ∀ ε > (0 : ℝ), ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ u : ℝ,
    |u - v| ≤ δ → ScaleSlope (φ u) ε δ (fun i : Fin n ↦ s.obs i ω)}) atTop (𝓝 0)

def LineJoinSlope (s : IIDSample P ν) (φ : ℝ → ℝ → ℝ) (v : ℝ) : Prop :=
  ∃ k > 0, ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ u : ℝ,
    |u - v| ≤ δ → JoinSlope (φ u) k δ (fun i : Fin n ↦ s.obs i ω)}) atTop (𝓝 0)

end Asymptotics.ThinEdge
