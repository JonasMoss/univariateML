module

public import UnivariateML.Family.Student2Slash

import Mathlib.Tactic

set_option linter.style.header false

/-! The exact strict collapse comparison on the atlas's unit paired sample.

## Deviations

The separate equality example on the max-defined path is still open.
-/

@[expose] public section

namespace UnivariateML.AE16Slash

open Real StudentSlash SkewLSSlash

/-- Every finite positive-scale likelihood on the unit paired sample is
strictly below its vertical collapse value at the repeated zero. -/
theorem unit_pair_strict_collapse (m : ℝ) {s : ℝ} (hs : 0 < s) :
    likelihood ![0,0,-1,1] m s < collapseValue ![0,0,-1,1] 0 := by
  classical
  have hPair : likelihood ![0,0,-1,1] m s = pairedBlock 1 m s := by
    simp [likelihood, pairedBlock, Fin.prod_univ_four, pow_two, mul_assoc]
  have hCount : ties (fun i : Fin 4 ↦ (![0,0,-1,1] : Fin 4 → ℝ) i - 0) = 2 := by
    have h : (Finset.univ.filter fun i : Fin 4 ↦ (![0,0,-1,1] : Fin 4 → ℝ) i - 0 = 0) =
        {0, 1} := by
      ext i
      fin_cases i <;> norm_num
    unfold ties
    rw [h]
    norm_num
  have hTrace : collapseValue ![0,0,-1,1] 0 = pairedTrace 1 := by
    rw [collapseValue, hCount, Finset.prod_filter, Fin.prod_univ_four]
    norm_num [pairedTrace]
    <;> ring
  rw [hPair, hTrace]
  exact paired_block_lt_collapse (by norm_num) hs m

end UnivariateML.AE16Slash

end
