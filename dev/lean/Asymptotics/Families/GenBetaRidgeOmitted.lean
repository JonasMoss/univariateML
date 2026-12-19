module

public import Asymptotics.Families.GenBetaRidgeLayout

set_option linter.style.header false

/-! # Coverage of the central log-power window

Every point outside the full blocks lies in an intervening gap or within
two block lengths of the upper endpoint. A bound proportional to interval
length plus one, divided by log n, vanishes when summed over these gaps
and the terminal interval.

## Deviations

The covering intervals may overlap. The bound on their total cost is
deterministic and assumes a common constant across all intervals.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def omitted (n : ℕ) (t : ℝ) :=
  (∃ i, t - (origin n i + blockLength n) ∈ Icc 0 (60 * radius n)) ∨
    t - (log n - 10 * radius n - 2 * blockLength n) ∈ Icc 0 (2 * blockLength n)

theorem window_cover :
    ∀ᶠ n : ℕ in atTop, (∀ i, Icc (origin n i) (origin n i + blockLength n) ⊆ window n) ∧
      ∀ t ∈ window n, (∃ i, t ∈ Icc (origin n i) (origin n i + blockLength n)) ∨ omitted n t := by
  filter_upwards [blockCount_bounds, radius_atTop.eventually (eventually_ge_atTop 60)]
    with n hc hr
  let d := blockLength n + 60 * radius n
  have hr' : 0 < radius n := by linarith
  have hb : 60 * radius n ≤ blockLength n := by
    change _ ≤ radius n ^ 2
    nlinarith
  have hd : 0 < d := by unfold d; linarith
  have hlo : (blockCount n : ℝ) * d ≤ log n - 20 * radius n := hc.1
  have hhi : log n - 20 * radius n < ((blockCount n : ℝ) + 1) * d := hc.2
  constructor
  · intro i t ht
    have hi : (i.val : ℝ) + 1 ≤ blockCount n := by exact_mod_cast i.isLt
    change 10 * radius n + i.val * d ≤ t ∧ t ≤ 10 * radius n + i.val * d + blockLength n at ht
    change 10 * radius n ≤ t ∧ t ≤ log n - 10 * radius n
    constructor
    · linarith only [ht.1, mul_nonneg (Nat.cast_nonneg (α := ℝ) i.val) hd.le]
    · have hbd : blockLength n ≤ d := by unfold d; linarith
      linarith only [ht.2, hbd, hlo, mul_le_mul_of_nonneg_right hi hd.le]
  intro t ht
  change 10 * radius n ≤ t ∧ t ≤ log n - 10 * radius n at ht
  let k := ⌊(t - 10 * radius n) / d⌋₊
  have hk : (k : ℝ) * d ≤ t - 10 * radius n :=
    (le_div_iff₀ hd).mp (Nat.floor_le (div_nonneg (sub_nonneg.mpr ht.1) hd.le))
  by_cases h : k < blockCount n
  · let i : Fin (blockCount n) := ⟨k, h⟩
    have hl : origin n i ≤ t := by
      change 10 * radius n + (k : ℝ) * d ≤ t
      linarith only [hk]
    by_cases hu : t ≤ origin n i + blockLength n
    · exact Or.inl ⟨i, hl, hu⟩
    refine Or.inr (Or.inl ⟨i, sub_nonneg.mpr (le_of_not_ge hu), ?_⟩)
    have hk' : t - 10 * radius n < ((k : ℝ) + 1) * d :=
      (div_lt_iff₀ hd).mp (Nat.lt_floor_add_one _)
    change t - (10 * radius n + (k : ℝ) * d + blockLength n) ≤ 60 * radius n
    have he : d = blockLength n + 60 * radius n := rfl
    linarith only [hk', he]
  have hi : (blockCount n : ℝ) * d ≤ (k : ℝ) * d :=
    mul_le_mul_of_nonneg_right (Nat.cast_le.mpr (le_of_not_gt h)) hd.le
  have hbd : d ≤ 2 * blockLength n := by unfold d; linarith
  exact Or.inr (Or.inr ⟨by linarith only [hi, hhi, hk, hbd], by linarith only [ht.2]⟩)

theorem omitted_zero (C : ℝ) :
    Tendsto (fun n : ℕ ↦ (blockCount n : ℝ) * (C * (60 * radius n + 1) / log n) +
      C * (2 * blockLength n + 1) / log n) atTop (𝓝 0) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have hg := (radius_atTop.const_div_atTop (C * 60)).add (blockLength_top.const_div_atTop C)
  have h := (block_fraction.mul hg).add
    ((block_ratio.const_mul (C * 2)).add (hlog.const_div_atTop C))
  simp only [mul_zero, add_zero] at h
  refine h.congr' ?_
  filter_upwards [hlog.eventually (eventually_gt_atTop 0),
    radius_atTop.eventually (eventually_gt_atTop 0)] with n hn hr
  change 0 < log n at hn
  simp only [Function.comp_apply, blockLength, radius]
  unfold radius at hr
  field_simp

#print axioms window_cover
#print axioms omitted_zero

end
end Asymptotics.GenBetaRidge
end
