module

public import Asymptotics.Families.SgedScalar
public import Asymptotics.Families.SgedThinLaw

set_option linter.style.header false

/-! # Identification of the two free-skew SGED profile maximizers

The marginal law of each thinned arrival sequence suffices for
simultaneous almost sure identification.

## Deviations

These assertions concern the limiting coupled experiment.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedScalar
open BhattRace (Path law)
open Twopiece4GedGlobalPoisson

theorem identified : ∀ᵐ w ∂law, SgedFree.Identified w (winner w) :=
  identified_of_marginal SgedThin.preserving

theorem exists_winner : ∃ p : Path → Bool → ℝ, (∀ᵐ w ∂law, SgedFree.Identified w (p w)) ∧
    Measurable (fun w ↦ SgedFree.target w (p w)) := ⟨winner,identified,target_measurable⟩

theorem winner_law (b : Bool) :
    law.map (fun w ↦ winner w b) = stdExpSpace.map choose := by
  change law.map (choose ∘ (diff ∘ SgedThin.thinned b)) = _
  have h := diff_preserving b (SgedThin.preserving b)
  rw [← Measure.map_map choose_measurable h.measurable, h.map_eq]

end Asymptotics.SgedScalar
