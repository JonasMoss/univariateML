module

public import Asymptotics.Families.EdgePath
public import Asymptotics.Families.EdgeUnique
public import Asymptotics.Families.EdgeAttain
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar

set_option linter.style.header false

/-! # A unique winner on every finite arrival window

For a joint density of the raw marks, normalization by the last mark
preserves the negligible set of ties. A strict gain over the hard trial
is attained away from zero width for a loss tending to infinity.

## Deviations

The claim concerns the limiting criterion on a finite window with
positive last arrival. No independence of the marks is needed.
-/

public section
open Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

theorem window_winner {loss d : ℝ → ℝ} (h : IdentifyingLoss loss d)
    (ht : Tendsto loss atTop atTop) {k : ℕ} {p : Measure (Window k)} (hp : p ≪ volume) :
    ∀ᵐ z ∂p, 0 < z.1.2 → ∃! i, IsMaxOn (objective loss z) univ i := by
  have ha := ae_finite (k := k) volume volume volume h
    (p := volume) (Measure.AbsolutelyContinuous.refl _)
  filter_upwards [hp.ae_le (ae_ratios ha)] with z hz hs
  obtain ⟨i,hi⟩ := finite_attain h ht (ratios z).1.1 hs (ratios z).2
  exact ⟨i,hi,fun _ hj ↦ hz hs hs hj hi⟩

end Asymptotics.ThinEdge
