module

public import Asymptotics.Families.GenBetaRidgeBlockCount

set_option linter.style.header false

/-! # Regular lattice for the stationary ridge blocks

Use spacing 1 / √(log n) within every block. Rounding down covers the
whole block within one mesh step. The total number of signed tests is
bounded by four times the scan length divided by the mesh size.

## Deviations

The last lattice point need not coincide with the right endpoint.
-/

@[expose] public section
open Real Filter Set
namespace Asymptotics.GenBetaRidge
noncomputable section

def points (n : ℕ) := ⌊blockLength n * sqrt (log n)⌋₊ + 1

def lattice (n : ℕ) (j : Fin (points n)) := j.val / sqrt (log n)

theorem lattice_spec : ∀ᶠ n : ℕ in atTop,
    (∀ j, lattice n j ∈ Icc 0 (blockLength n)) ∧
    (∀ y ∈ Icc 0 (blockLength n), ∃ j, |y - lattice n j| ≤ 1 / sqrt (log n)) ∧
    (Fintype.card (Bool × Fin (blockCount n) × Fin (points n)) : ℝ) ≤
      4 * log n * sqrt (log n) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [blockCount_bounds, radius_atTop.eventually (eventually_ge_atTop 0),
    blockLength_top.eventually (eventually_ge_atTop 1),
    (tendsto_sqrt_atTop.comp hlog).eventually (eventually_ge_atTop 1)] with n hc hr hb hs
  change 1 ≤ sqrt (log n) at hs
  have hp := one_pos.trans_le hs
  have hprod := one_le_mul_of_one_le_of_one_le hb hs
  have hf := Nat.floor_le (zero_le_one.trans hprod)
  refine ⟨?_, ?_, ?_⟩
  · intro j
    refine ⟨div_nonneg (Nat.cast_nonneg _) hp.le, (div_le_iff₀ hp).mpr ?_⟩
    exact (Nat.cast_le.mpr (Nat.le_of_lt_succ j.isLt)).trans hf
  · rintro y ⟨hl, hu⟩
    let j : Fin (points n) := ⟨⌊y * sqrt (log n)⌋₊, Nat.lt_succ_of_le
      (Nat.floor_mono (mul_le_mul_of_nonneg_right hu hp.le))⟩
    have hlo : (j.val : ℝ) ≤ y * sqrt (log n) := Nat.floor_le (mul_nonneg hl hp.le)
    have hhi : y * sqrt (log n) < j.val + 1 := Nat.lt_floor_add_one _
    refine ⟨j, ?_⟩
    rw [lattice, abs_of_nonneg (sub_nonneg.mpr ((div_le_iff₀ hp).mpr hlo)),
      sub_le_iff_le_add, ← add_div]
    exact (le_div_iff₀ hp).mpr (by linarith)
  · have hlen : (blockCount n : ℝ) * blockLength n ≤ log n := by
      unfold radius at hr
      refine le_trans ?_ (hc.1.trans (sub_le_self _ (by positivity)))
      exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (Nat.cast_nonneg _)
    have hpoints : (points n : ℝ) ≤ 2 * (blockLength n * sqrt (log n)) := by
      rw [points, Nat.cast_add, Nat.cast_one]
      linarith
    simp only [Fintype.card_prod, Fintype.card_fin, Fintype.card_bool, Nat.cast_mul, Nat.cast_ofNat]
    calc
      _ ≤ 2 * (blockCount n * (2 * (blockLength n * sqrt (log n)))) := by gcongr
      _ = 4 * (blockCount n * blockLength n) * sqrt (log n) := by ring
      _ ≤ _ := by gcongr

#print axioms lattice_spec

end
end Asymptotics.GenBetaRidge
end
