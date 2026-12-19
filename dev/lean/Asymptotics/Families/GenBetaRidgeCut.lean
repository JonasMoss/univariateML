module

public import Asymptotics.Families.GenBetaRidgeLayout

set_option linter.style.header false

/-! # Splitting the separated blocks at a fixed fraction

For a cut at fraction r, the total block lengths on the two sides divided
by log n tend to r and 1 - r. This also places every point of the first
group below r plus any fixed tolerance on the normalized log-power scale,
with the corresponding lower bound on the second group.

## Deviations

The location bounds apply to the retained blocks. The gaps between blocks
need a separate excursion bound.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def cut (r : ℝ) (n : ℕ) := ⌊r * blockCount n⌋₊

variable {r : ℝ}

theorem cut_le (hr : r ∈ Icc (0 : ℝ) 1) (n : ℕ) : cut r n ≤ blockCount n := by
  have h : r * blockCount n ≤ (blockCount n : ℝ) :=
    mul_le_of_le_one_left (Nat.cast_nonneg _) hr.2
  simpa only [cut, Nat.floor_natCast] using Nat.floor_mono h

theorem cut_fraction (hr : r ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun n ↦ (cut r n : ℝ) * (blockLength n / log n)) atTop (𝓝 r) := by
  have h := ((tendsto_nat_floor_mul_div_atTop hr.1).comp
    ((tendsto_natCast_atTop_atTop (R := ℝ)).comp blockCount_top)).mul block_fraction
  rw [mul_one] at h
  refine h.congr' ?_
  filter_upwards [blockCount_top.eventually (eventually_gt_atTop 0)] with n hn
  change (cut r n : ℝ) / blockCount n * ((blockCount n : ℝ) * _) = _
  rw [← mul_assoc, div_mul_cancel₀ _ (Nat.cast_pos.mpr hn).ne']

theorem rest_fraction (hr : r ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun n ↦ ((blockCount n - cut r n : ℕ) : ℝ) * (blockLength n / log n))
      atTop (𝓝 (1 - r)) := by
  refine (block_fraction.sub (cut_fraction hr)).congr ?_
  intro n
  rw [Nat.cast_sub (cut_le hr n), sub_mul]

theorem cut_position (hr : r ∈ Icc (0 : ℝ) 1) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ i : Fin (blockCount n),
      ∀ t ∈ Icc (origin n i) (origin n i + blockLength n),
        (i.val < cut r n → t / log n ≤ r + δ) ∧
        (cut r n ≤ i.val → r - δ ≤ t / log n) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [hlog.eventually (eventually_gt_atTop 0), blockCount_bounds,
    radius_atTop.eventually (eventually_ge_atTop 0),
    blockLength_top.eventually (eventually_ge_atTop 0),
    (cut_fraction hr).eventually (le_mem_nhds (sub_lt_self r hd)),
    (rest_fraction hr).eventually (le_mem_nhds (sub_lt_self (1 - r) hd))]
    with n hn hb hR hB hl hu
  change 0 < log n at hn
  have hcount : (blockCount n : ℝ) * (blockLength n + 60 * radius n) ≤
      log n - 20 * radius n := hb.1
  rw [← mul_div_assoc, le_div_iff₀ hn] at hl
  rw [Nat.cast_sub (cut_le hr n), ← mul_div_assoc, le_div_iff₀ hn] at hu
  intro i t ht
  unfold origin at ht
  constructor
  · intro hi
    have hj : (i.val : ℝ) + 1 ≤ cut r n := by exact_mod_cast hi
    have hk : (i.val : ℝ) ≤ blockCount n := by exact_mod_cast i.isLt.le
    rw [div_le_iff₀ hn]
    linarith only [ht.2, hcount, hu, hR, mul_le_mul_of_nonneg_right hj hB,
      mul_le_mul_of_nonneg_right hk hR]
  · intro hi
    have hj : (cut r n : ℝ) ≤ i.val := Nat.cast_le.mpr hi
    rw [le_div_iff₀ hn]
    linarith only [ht.1, hl, hR, mul_le_mul_of_nonneg_right hj hB,
      mul_nonneg (Nat.cast_nonneg (α := ℝ) i.val) hR]

#print axioms cut_le
#print axioms cut_fraction
#print axioms rest_fraction
#print axioms cut_position

end
end Asymptotics.GenBetaRidge
end
