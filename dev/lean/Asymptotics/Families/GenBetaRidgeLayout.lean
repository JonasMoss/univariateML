module

public import Asymptotics.Families.GenBetaRidgeBlockCount
public import Asymptotics.Families.GenBetaRidgeRowBounds

set_option linter.style.header false

/-! # Location of the separated blocks

Translate a common grid of offsets to every full block. The resulting
powers lie in the central window and points from distinct blocks have
logarithmic separation at least sixty log-log units.

## Deviations

The grid may be irregular or empty. No coverage within a block is asserted.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def origin (n : ℕ) (i : Fin (blockCount n)) :=
  10 * radius n + i.val * (blockLength n + 60 * radius n)

theorem layout :
    ∀ᶠ n : ℕ in atTop, ∀ {J : Type} (t : J → ℝ), (∀ j, t j ∈ Icc 0 (blockLength n)) →
      (∀ i j, Valid n (exp (t j + origin n i))) ∧
      (∀ i k : Fin (blockCount n), i ≠ k → ∀ j l,
        60 * radius n ≤ |(t j + origin n i) - (t l + origin n k)|) := by
  filter_upwards [blockCount_bounds, radius_atTop.eventually (eventually_ge_atTop 0),
    blockLength_top.eventually (eventually_ge_atTop 0)] with n hc hr hb
  have hd : 0 ≤ blockLength n + 60 * radius n := by positivity
  have hcount : (blockCount n : ℝ) * (blockLength n + 60 * radius n) ≤
      log n - 20 * radius n := hc.1
  intro J t ht
  constructor
  · intro i j
    refine Or.inr ⟨t j + origin n i, ?_, rfl⟩
    have hi : (i.val : ℝ) + 1 ≤ blockCount n := by exact_mod_cast i.isLt
    change 10 * radius n ≤ _ ∧ _ ≤ log n - 10 * radius n
    unfold origin
    constructor
    · linarith only [(ht j).1, mul_nonneg (Nat.cast_nonneg (α := ℝ) i.val) hd]
    · linarith only [(ht j).2, hr, hcount, mul_le_mul_of_nonneg_right hi hd]
  have gap (i k : Fin (blockCount n)) (hik : i < k) (j l : J) :
      60 * radius n ≤ (t l + origin n k) - (t j + origin n i) := by
    have hi : (i.val : ℝ) + 1 ≤ k.val := by exact_mod_cast (show i.val + 1 ≤ k.val from hik)
    unfold origin
    linarith only [(ht j).2, (ht l).1, mul_le_mul_of_nonneg_right hi hd]
  intro i k hik j l
  rcases lt_or_gt_of_ne hik with h | h
  · rw [abs_sub_comm]
    exact (gap i k h j l).trans (le_abs_self _)
  · exact (gap k i h l j).trans (le_abs_self _)

#print axioms layout

end
end Asymptotics.GenBetaRidge
end
