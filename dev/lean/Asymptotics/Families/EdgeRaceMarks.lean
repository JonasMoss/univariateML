module

public import Asymptotics.Families.EdgeClock
public import Asymptotics.Families.Twopiece4ExponentialRace

set_option linter.style.header false

/-! # Marks along finite exponential races and their limiting clock

## Deviations

The infinite sum is interpreted on diverging clock paths for marks
vanishing above a finite threshold.
-/

@[expose] public section

namespace Asymptotics.ThinEdge
open Twopiece4ExponentialRace

variable {T : Type*} [MetricSpace T] [CompactSpace T]

noncomputable def clockMarks (c : ℝ) (g : ℝ → C(T, ℝ)) (w : ℕ → ℝ) :=
  ∑' i, g (clock w i / c)

noncomputable def raceMarks (c : ℝ) (g : ℝ → C(T, ℝ)) (n : ℕ) (w : ℕ → ℝ) :=
  ∑ i : Fin n, g ((n : ℝ) * arrivals n c (fun j ↦ w j.val) i)

end Asymptotics.ThinEdge
