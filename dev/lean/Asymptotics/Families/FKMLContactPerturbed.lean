module

public import Asymptotics.Families.FKMLContactShiftFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Variable observation shifts in the FKML contact expansion

A different retreat at the minimum keeps the logarithm finite. Only
the uniform bound on the shifts is needed in the vector expansion.

## Deviations
No assertion about a likelihood maximum is made for perturbed data.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact


namespace Regular

def Perturbed (p u : ℕ → ℝ) (t m : ℝ) (n : ℕ) :=
  ∀ j < n, p j ∈ Ioo (0 : ℝ) 1 ∧ u j ∈ Ico (0 : ℝ) 1 ∧
    (∃ r ∈ Icc 0 m, gap 1 t (u j) = gap 1 t (p j) - r ∧ p j - u j ≤ r) ∧
    u j ≤ p j ∧ p j - u j ≤ m

theorem ShiftSample.perturbed {p u : ℕ → ℝ} {t m : ℝ} {n : ℕ}
    (h : ShiftSample p u t m n) (hm : 0 ≤ m) : Perturbed p u t m n := by
  intro j hj
  obtain ⟨hp, hu, he, hl, hd⟩ := h j hj
  exact ⟨hp, hu, ⟨m, ⟨hm, le_rfl⟩, he, hd⟩, hl, hd⟩

end Regular
end Asymptotics.FKMLContact
