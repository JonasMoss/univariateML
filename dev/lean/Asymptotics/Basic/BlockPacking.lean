module

public import Mathlib.Algebra.Order.Archimedean.Real.Basic
import Mathlib.Algebra.Order.Floor.Semifield
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Packing separated subgrids for interval maxima

Covering a long interval by short consecutive intervals gives an upper
bound for its maximum. For a lower bound, select a grid inside each
complete interval, leaving a gap at the right edge. Clamping the target
points keeps their approximations inside the desired intervals.

## Deviations

Only coverage to the stated tolerance is needed. Repetitions are allowed
both in the input grid and within each selected subgrid.
-/

@[expose] public section
open Set
namespace Asymptotics.BlockPacking
noncomputable section

def count (B d : ℝ) := ⌊B / d⌋₊

def size (d h : ℝ) := ⌊d / h⌋₊ + 1

variable {J : Type*} {B d g h : ℝ}

theorem cover (t : J → ℝ) (hd : 0 < d) (ht : ∀ j, t j ∈ Icc 0 B) :
    ∀ j, ∃ i : Fin (count B d + 1), t j - i.val * d ∈ Icc 0 d := by
  intro j
  obtain ⟨hl,hu⟩ := ht j
  refine ⟨⟨⌊t j / d⌋₊, Nat.lt_succ_of_le (Nat.floor_mono
    (div_le_div_of_nonneg_right hu hd.le))⟩, ?_⟩
  simp only [mem_Icc]
  exact ⟨sub_nonneg.mpr ((le_div_iff₀ hd).mp (Nat.floor_le (div_nonneg hl hd.le))),
    by linarith [(div_lt_iff₀ hd).mp (Nat.lt_floor_add_one (t j / d))]⟩

private theorem separation (hd : 0 < d) {m : ℕ} {i k : Fin m} {x y : ℝ}
    (hi : x - i.val * d ∈ Icc 0 (d - g)) (hk : y - k.val * d ∈ Icc 0 (d - g))
    (hik : i < k) :
    g ≤ y - x := by
  have h : (i.val : ℝ) + 1 ≤ k.val := by
    exact_mod_cast (Nat.succ_le_of_lt (show i.val < k.val from hik))
  linarith only [hi.2, hk.1, mul_le_mul_of_nonneg_right h hd.le]

theorem pack (t : J → ℝ) (hb : 0 ≤ B) (hg : 0 < g) (hd : g < d)
    (hh : 0 < h) (hh' : 4 * h < d - g) (ht : ∀ x ∈ Icc 0 B, ∃ j, |x - t j| ≤ h) :
    ∃ f : Fin (count B d) → Fin (size d h) → J,
      (∀ i j, t (f i j) - i.val * d ∈ Icc 0 (d - g)) ∧
      (∀ i, ∀ x ∈ Ioo 0 (d - g), ∃ j, |x - (t (f i j) - i.val * d)| ≤ 4 * h) ∧
      ∀ i k, i ≠ k → ∀ j l, g ≤ |t (f i j) - t (f k l)| := by
  have hd' := hg.trans hd
  let c (j : Fin (size d h)) := min (max (j.val * h) h) (d - g - h)
  have cl (j) : h ≤ c j := le_min (le_max_right _ _) (by linarith)
  have cu (j) : c j ≤ d - g - h := min_le_right _ _
  have hprobe (i : Fin (count B d)) (j : Fin (size d h)) :
      i.val * d + c j ∈ Icc 0 B := by
    have he : (i.val : ℝ) + 1 ≤ B / d := by
      refine le_trans ?_ (Nat.floor_le (div_nonneg hb hd'.le))
      exact_mod_cast (Nat.succ_le_of_lt i.isLt)
    exact ⟨add_nonneg (mul_nonneg (Nat.cast_nonneg _) hd'.le) (hh.le.trans (cl j)),
      by linarith [(le_div_iff₀ hd').mp he, cu j]⟩
  choose f hf using fun i j ↦ ht _ (hprobe i j)
  have hin (i j) : t (f i j) - i.val * d ∈ Icc 0 (d - g) := by
    obtain ⟨hl,hu⟩ := abs_le.mp (hf i j)
    exact ⟨by linarith [cl j], by linarith [cu j]⟩
  refine ⟨f, hin, ?_, ?_⟩
  · intro i x hx
    obtain ⟨hl,hu⟩ := hx
    let j : Fin (size d h) := ⟨⌊x / h⌋₊, Nat.lt_succ_of_le
      (Nat.floor_mono (div_le_div_of_nonneg_right (by linarith : x ≤ d) hh.le))⟩
    have h₁ : x - h ≤ c j := by
      apply le_min
      · apply le_trans _ (le_max_left _ _)
        change x - h ≤ (⌊x / h⌋₊ : ℝ) * h
        linarith [(div_lt_iff₀ hh).mp (Nat.lt_floor_add_one (x / h))]
      linarith
    have h₂ : c j ≤ x + h := by
      apply le_trans (min_le_left _ _)
      apply max_le
      · exact ((le_div_iff₀ hh).mp (Nat.floor_le (div_nonneg hl.le hh.le))).trans
          (le_add_of_nonneg_right hh.le)
      linarith
    obtain ⟨h₃,h₄⟩ := abs_le.mp (hf i j)
    exact ⟨j, abs_le.mpr ⟨by linarith, by linarith⟩⟩
  intro i k hik j l
  rcases lt_or_gt_of_ne (show i.val ≠ k.val from fun e ↦ hik (Fin.ext e)) with h | h
  · rw [abs_sub_comm]
    exact (separation hd' (hin i j) (hin k l) h).trans (le_abs_self _)
  exact (separation hd' (hin k l) (hin i j) h).trans (le_abs_self _)

end
end Asymptotics.BlockPacking
end
