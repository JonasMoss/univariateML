module

public import Asymptotics.Families.BroadExpansion

set_option linter.style.header false

/-! # Local join and log-scale slopes

The broad log likelihood increases at a positive rate in the join
near truth. Its local slope in log scale can be made arbitrarily
small. Exact width selection uses both bounds, even at separations
much smaller than the usual scale estimation rate.

## Deviations

The neighborhood is in physical coordinates and the score is centered
at the unit broad law. The probability bound is an outer probability.
-/

@[expose] public section

open MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def ScaleSlope (φ : ℝ → ℝ) (ε δ : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∀ d t u : ℝ, |d| ≤ δ → |t| ≤ δ → |u| ≤ δ →
    |(∑ i, broadGain φ (x i) d t) - (∑ i, broadGain φ (x i) d u)| ≤ n * ε * |t - u|

def ScaleFlat (s : IIDSample P ν) (φ : ℝ → ℝ) : Prop :=
  ∀ ε : ℝ, 0 < ε → ∃ δ > 0, Tendsto
    (fun n : ℕ ↦ P {ω | ¬ ScaleSlope φ ε δ (fun i : Fin n ↦ s.obs i ω)}) atTop (𝓝 0)

def JoinSlope (φ : ℝ → ℝ) (k δ : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∀ d e t : ℝ, |d| ≤ δ → |e| ≤ δ → |t| ≤ δ → d ≤ e →
    k * n * (e - d) ≤ (∑ i, broadGain φ (x i) e t) - (∑ i, broadGain φ (x i) d t)

def JoinSlopeLaw (s : IIDSample P ν) (φ : ℝ → ℝ) : Prop :=
  ∃ k > 0, ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ JoinSlope φ k δ
    (fun i : Fin n ↦ s.obs i ω)}) atTop (𝓝 0)

end Asymptotics.ThinEdge
