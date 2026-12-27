module

public import Asymptotics.Families.FKMLShiftBasic
import all Asymptotics.Families.FKMLMixedDrift
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Empirical curvature from the fast FKML tail

## Deviations
Issue #114. The probability band and radius depend on the desired
curvature factor. The bound is simultaneous for both location shifts.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {t r : ℝ}

/-- A small fixed band has order n observations. The inverse square of
their gap can offset any fixed quadratic cost because 2t exceeds one. -/
theorem charge_dominates (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ m b : ℝ, |m| ≤ δ → |b| ≤ δ →
      M * n * (m - b) ^ 2 ≤ ∑ i ∈ Finset.range n, charge t r (s.obs i w) m b := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  obtain ⟨c, hc, hk⟩ := cutoff (show 0 < 2 * t - 1 by linarith [ht.1])
    (show 0 < 1 / (50 * M) by positivity)
  have hc0 := hc.1
  have hd := rpow_pos_of_pos hc0 t
  have hu : 50 * M * (c ^ t) ^ 2 ≤ c := by
    rw [le_div_iff₀ (by positivity)] at hk
    have hh := mul_le_mul_of_nonneg_right hk hc0.le
    rw [mul_right_comm, show c ^ (2 * t - 1) * c = (c ^ t) ^ 2 by
      rw [← rpow_add_one hc0.ne', sub_add_cancel, ← rpow_mul_natCast hc0.le]
      push_cast
      ring_nf] at hh
    linarith
  refine ⟨c ^ t, hd, ?_⟩
  filter_upwards [band s hc] with w hw
  filter_upwards [hw] with n hn m b hm hb
  apply le_of_mul_le_mul_left _ (show 0 < (5 * c ^ t) ^ 2 by positivity)
  calc
    _ ≤ (m - b) ^ 2 * ((n : ℝ) * (c / 2)) := by
      nlinarith only [mul_le_mul_of_nonneg_right hu
        (show 0 ≤ (n : ℝ) * (m - b) ^ 2 by positivity)]
    _ ≤ _ := mul_le_mul_of_nonneg_left hn (sq_nonneg _)
    _ ≤ _ := by
      rw [Finset.mul_sum, Finset.mul_sum]
      refine Finset.sum_le_sum fun i _ ↦ ?_
      rw [Set.indicator, charge]
      split
      · rename_i hp
        have hp' : s.obs i w ∈ Ioc (0 : ℝ) (1 / 2) := ⟨hp.1, hp.2.le.trans hc.2.le⟩
        have hg0 : 0 < gap t r (s.obs i w) := (rpow_pos_of_pos hp'.1 t).trans_le
          (power_le_gap ht0 hr' ⟨hp'.1.le, by linarith [hp'.2]⟩)
        have hg : gap t r (s.obs i w) ≤ 3 * c ^ t := by
          apply (gap_le_power_add ht0 hr' ⟨hp'.1.le, hp'.2⟩).trans
          nlinarith [rpow_le_rpow hp.1.le hp.2.le ht0.le,
            self_le_rpow_of_le_one hc0.le (show c ≤ 1 by linarith [hc.2]) ht.2.le,
            ht.2, hp.2, hp.1]
        have hpos : 0 < gap t r (s.obs i w) + |m| + |b| := by positivity
        have hle : gap t r (s.obs i w) + |m| + |b| ≤ 5 * c ^ t := by linarith
        rw [mul_one, div_pow, ← mul_div_assoc, le_div_iff₀ (sq_pos_of_pos hpos), mul_comm]
        exact mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hpos.le hle 2) (sq_nonneg _)
      · rw [mul_zero]; positivity

end Asymptotics.FKMLMixed
