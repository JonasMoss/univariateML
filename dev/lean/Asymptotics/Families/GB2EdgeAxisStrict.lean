module

public import Asymptotics.Families.GB2EdgeKink

set_option linter.style.header false

/-! # Strict contact inequalities at a double Pareto winner

Between consecutive marks the sum of overshoots is affine. Shifting
the contact and moving the width by half the shift yields a strict
inequality even if a one-sided derivative at fixed width vanishes.

## Deviations

This pathwise statement concerns the double Pareto axis of the limiting
experiment. It does not assert that this axis is selected.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge

variable {E : ℕ → ℝ} {p : Trial}

private theorem affine_cost (h : Arrival E) {i : ℕ} {d : ℝ}
    (hl : E i - E 0 ≤ d) (hr : d ≤ E (i + 1) - E 0) :
    overshoots E d = ((i + 1 : ℕ) : ℝ) * d - ∑ j ∈ Finset.range (i + 1), (E j - E 0) := by
  have hz (j : ℕ) (hj : j ∉ Finset.range (i + 1)) :
      max (d - (E j - E 0)) 0 = 0 := by
    have hij := not_lt.mp (mt Finset.mem_range.mpr hj)
    exact max_eq_right (sub_nonpos.mpr (hr.trans (sub_le_sub_right (h.strict.monotone hij) _)))
  rw [overshoots, tsum_eq_sum hz]
  have he (j : ℕ) (hj : j ∈ Finset.range (i + 1)) :
      max (d - (E j - E 0)) 0 = d - (E j - E 0) := by
    have hj' := Nat.lt_succ_iff.mp (Finset.mem_range.mp hj)
    exact max_eq_left (sub_nonneg.mpr ((sub_le_sub_right (h.strict.monotone hj') _).trans hl))
  rw [Finset.sum_congr rfl he, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_range, nsmul_eq_mul]

private theorem kink_shift (h : Arrival E) (hu : p.u = 0) (hp : Wins (limit E) (some p))
    {i : ℕ} {z : ℝ} (hl : E i - E 0 ≤ p.w * p.b) (hr : p.w * p.b ≤ E (i + 1) - E 0)
    (hzl : E i - E 0 ≤ z) (hzr : z ≤ E (i + 1) - E 0)
    (hne : z ≠ p.w * p.b) (hw : 0 < p.w + (z - p.w * p.b) / 2) :
    (z - p.w * p.b) * (p.w - ((i + 1 : ℕ) : ℝ)) < 0 := by
  obtain ⟨hs,hv,_⟩ := kink_optimal h hu hp
  let w := p.w + (z - p.w * p.b) / 2
  have ht : z - w - overshoots E z / w ≤ p.w * p.b - 2 * p.w := by
    rw [← hv, ← kink_profile hw]
    exact hp (some ⟨w, 0, 1, z / w, hw, le_rfl, zero_le_one, zero_add _⟩)
  have hc : z - w - (p.w * p.b - 2 * p.w) ≤ overshoots E z / w := by linarith only [ht]
  have hb := (le_div_iff₀ hw).mp hc
  rw [affine_cost h hzl hzr] at hb
  rw [affine_cost h hl hr] at hs
  unfold w at hb
  nlinarith only [hs,hb,sq_pos_of_ne_zero (sub_ne_zero.mpr hne)]

private theorem right_strict (h : Arrival E) (hu : p.u = 0) (hp : Wins (limit E) (some p))
    {i : ℕ} (hl : E i - E 0 ≤ p.w * p.b) (hr : p.w * p.b < E (i + 1) - E 0) :
    p.w < ((i + 1 : ℕ) : ℝ) := by
  have ht := kink_shift h hu hp hl hr.le (hl.trans hr.le) le_rfl hr.ne'
    (add_pos p.pos (half_pos (sub_pos.mpr hr)))
  exact sub_neg.mp (neg_of_mul_neg_right ht (sub_pos.mpr hr).le)

theorem kink_strict (h : Arrival E) (hu : p.u = 0) (hp : Wins (limit E) (some p)) :
    ∃ j : ℕ, p.w * p.b = E j - E 0 ∧ (j : ℝ) < p.w ∧ p.w < (j : ℝ) + 1 := by
  have hd := mul_pos p.pos (kink_bounds h hu hp).1
  have hex : ∃ j, p.w * p.b ≤ E j - E 0 := by
    obtain ⟨j,hj,hhalf,hlarge⟩ := ((eventually_gt_atTop (0 : ℕ)).and
      ((h.growth.eventually_const_lt (show (1 : ℝ) / 2 < 1 by norm_num)).and
        (tendsto_natCast_atTop_atTop.eventually
          (eventually_gt_atTop (2 * (E 0 + p.w * p.b)))))).exists
    have hh := (lt_div_iff₀ (Nat.cast_pos.mpr hj)).mp hhalf
    exact ⟨j,by linarith⟩
  obtain ⟨j,hr,hm⟩ : ∃ j, p.w * p.b ≤ E j - E 0 ∧ ∀ i < j, E i - E 0 < p.w * p.b :=
    ⟨Nat.find hex,Nat.find_spec hex,fun _ hi ↦ lt_of_not_ge (Nat.find_min hex hi)⟩
  cases j with
  | zero => linarith
  | succ i =>
    have hl := hm i (Nat.lt_succ_self _)
    obtain ⟨z,hz,hz'⟩ := exists_between
      (max_lt hl (sub_lt_self (p.w * p.b) p.pos))
    obtain ⟨hzl,hzw⟩ := max_lt_iff.mp hz
    have ht := kink_shift h hu hp hl.le hr hzl.le (hz'.le.trans hr) hz'.ne
      (by linarith [p.pos])
    have hw : ((i + 1 : ℕ) : ℝ) < p.w := by
      by_contra! hn
      exact ht.not_ge (mul_nonneg_of_nonpos_of_nonpos (sub_nonpos.mpr hz'.le)
        (sub_nonpos.mpr hn))
    have he := hr.eq_or_lt.resolve_right fun hh ↦ hw.not_ge (right_strict h hu hp hl.le hh).le
    have hnext := right_strict h hu hp he.ge
      (he.trans_lt (sub_lt_sub_right (h.strict (Nat.lt_succ_self _)) _))
    exact ⟨i + 1,he,hw,by simpa only [Nat.cast_add, Nat.cast_one] using hnext⟩

end Asymptotics.GB2Edge
end
