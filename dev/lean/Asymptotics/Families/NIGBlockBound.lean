module

public import Asymptotics.Families.NIGDistinctEscape
public import UnivariateML.Family.NIG2Criterion

set_option linter.style.header false

@[expose] public section
open Set

namespace Asymptotics.NIGDistinctEscape

open UnivariateML.NIG2Escape

/-- Pointwise boundedness of the block likelihood, as distinct from the
uniform integrable bound required by block Wald. -/
theorem distinct_block_bounded {n : ℕ} (hn : 4 ≤ n) {x : Fin n → ℝ}
    (hx : Function.Injective x) :
    BddAbove (joint x '' feasible) :=
  (UnivariateML.NIG2Criterion.nonempty_bounded_iff_massSafe x (by omega)).mpr
    (strict_mass_safe hn hx)

end Asymptotics.NIGDistinctEscape
