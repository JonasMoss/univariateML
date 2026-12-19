module

public import Asymptotics.Families.GenBetaRidgeCut
public import Asymptotics.Families.GenBetaRidgeRetained

set_option linter.style.header false

/-! # A marked portion of the retained ridge scan

Select one sign on the initial fraction of retained blocks. Compare its
maximum with that of the complementary signed grid at two separate levels.

## Deviations

The mark records block membership. It does not distinguish locations
within a block or include points omitted from the grid.
-/

@[expose] public section
open Real
namespace Asymptotics.GenBetaRidge
noncomputable section

abbrev RaceIndex (n : ℕ) := Bool × Fin (blockCount n) × Fin (points n)

abbrev tag (r : ℝ) (e : Bool) (n : ℕ) (j : RaceIndex n) : Prop :=
  j.2.1.val < cut r n ∧ j.1 = e

end
end Asymptotics.GenBetaRidge
end
