module

public import Asymptotics.Families.EdgeLineFamilies

set_option linter.style.header false

/-! # Local flatness of the joint broad likelihood

A two-point comparison controls the broad objective as both log width and
shape move, with a common small constant for all sufficiently small joins.

## Deviations

Only the broad sum is compared. The narrow penalty and the width
normalizer are separate.
-/

@[expose] public section

open MeasureTheory Filter Topology Real Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def BothSlope (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v ε δ : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∀ d : ℝ, |d| ≤ δ → ∀ z w : JointParam,
    dist z (jointPoint v).truth ≤ δ → dist w (jointPoint v).truth ≤ δ →
      |(∑ i, jointLog N φ (x i - d) z) - ∑ i, jointLog N φ (x i - d) w| ≤ n * ε * dist z w

def BothFlat (s : IIDSample P ν) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v : ℝ) : Prop :=
  ∀ ε > (0 : ℝ), ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ BothSlope N φ v ε δ
    (fun i : Fin n ↦ s.obs i ω)}) atTop (𝓝 0)

end Asymptotics.ThinEdge
