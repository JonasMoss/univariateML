module

public import Asymptotics.Families.GenBetaRidgeMesh
public import Asymptotics.Families.GenBetaRidgeOmitted

set_option linter.style.header false

/-! # Points of the window mesh lying in the discarded intervals

The gaps and the final remainder inherit a subgrid of the common
window mesh. Its size is bounded before any Gaussian comparison.

## Deviations

The intervals may overlap. Membership suffices here.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

def windowCount (n : ℕ) :=
  meshCount (10 * radius n) (log n - 10 * radius n) (meshWidth n)

def windowPoint (n : ℕ) (i : ℕ) := meshPoint (10 * radius n) (meshWidth n) i

abbrev GapIndex (n : ℕ) :=
  {j : Fin (windowCount n) // omitted n (windowPoint n j.val)}

instance gapFintype (n : ℕ) : Fintype (GapIndex n) := Fintype.ofFinite _

def gapPoint (n : ℕ) (i : GapIndex n) := windowPoint n i.val.val

theorem gap_spec : ∀ᶠ n : ℕ in atTop,
    (Fintype.card (GapIndex n) : ℝ) ≤ 2 * log n * sqrt (log n) ∧
    ∀ j, gapPoint n j ∈ window n ∧ omitted n (gapPoint n j) := by
  filter_upwards [central_window info_pos, (tendsto_log_atTop.comp
    (tendsto_natCast_atTop_atTop (R := ℝ))).eventually (eventually_ge_atTop 1)]
    with n hn hl
  change 1 ≤ log n at hl
  have hu : 10 * radius n ≤ log n - 10 * radius n := nonempty_Icc.mp hn.1
  have hr := hn.2.1
  constructor
  · have h : Fintype.card (GapIndex n) ≤ windowCount n := by
      simpa using Fintype.card_le_of_injective
        (fun j : GapIndex n ↦ j.val) Subtype.val_injective
    exact (Nat.cast_le.mpr h).trans (meshCount_log hl (by linarith) hu (by linarith))
  · intro j
    exact ⟨meshPoint_mem hu (by unfold meshWidth; positivity) j.val.isLt, j.property⟩

end
end Asymptotics.GenBetaRidge
end
