module

public import Asymptotics.Families.FKMLContactGapShiftZero
public import Asymptotics.Families.FKMLContactShiftFit
import all Asymptotics.Families.FKMLContactGapShiftZero
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Opposite-shape steps near an FKML contact at the lower constraint

From minus one every feasible shape step shortens the quantile, so
its inverse moves to the right. The density at the new inverse is
bounded above by the density at the old inverse with the new shape.
This yields a bound proportional to both the step and the probability.

## Deviations
Canonical contact on the left, opposite shape initially minus one.
Only the upper bound is asserted, including the fitted minimum.
-/

public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

private theorem no_longer {b u : ℝ} (hb : b ∈ Icc (-1 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    gap 1 b u ≤ gap 1 (-1) u := by
  have h := (FKMLWindows.opposite_bounds hb.1 hb.2 hu.1.le hu.2).2
  have he : FKMLWindows.opposite (-1) u = u / (1 - u) := by
    have hp := sub_pos.mpr hu.2
    simp only [FKMLWindows.opposite, neg_eq_zero, one_ne_zero, ↓reduceIte, rpow_neg_one]
    field_simp
    ring
  unfold gap
  rw [he]
  exact add_le_add le_rfl (mul_le_mul_of_nonneg_left h zero_le_one)

private theorem log_step {u v x : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) (hu' : u ≤ 1 / 2)
    (hv : v ∈ Ico u 1) (hx : 0 ≤ x) (hx' : -1 + x ≤ 1) :
    log ((1 + (1-v)^(-1 + x-1))⁻¹) - log ((1 + (1-u)^((-1 : ℝ)-1))⁻¹) ≤ 2*u*x := by
  have hp := sub_pos.mpr hu.2
  have hvp := sub_pos.mpr hv.2
  have h₁ := rpow_le_one hp.le (sub_le_self 1 hu.1.le) hx
  have h₂ := rpow_le_rpow_of_nonpos hvp (sub_le_sub_left hv.1 1) (sub_nonpos.mpr hx')
  have h : (1-u)^x * (1+(1-u)^((-1 : ℝ)-1)) ≤ 1 + (1-v)^(-1 + x-1) := by
    rw [mul_add, mul_one, ← rpow_add hp, show x + (-1 - 1) = -1 + x - 1 by ring]
    exact add_le_add h₁ h₂
  have hl := Real.log_le_log (by positivity) h
  rw [Real.log_mul (by positivity) (by positivity), Real.log_rpow hp] at hl
  have hm := log_le_sub_one_of_pos (inv_pos.mpr hp)
  rw [Real.log_inv] at hm
  have hc : (1-u)⁻¹ ≤ 1 + 2*u := by
    rw [inv_le_iff_one_le_mul₀ hp]
    nlinarith [hu.1]
  rw [Real.log_inv, Real.log_inv]
  linarith only [hl, mul_le_mul_of_nonneg_left (show -log (1-u) ≤ 2*u by linarith) hx]

private theorem density_step {u x : ℝ} (hu : u ∈ Ico (0 : ℝ) (1 / 6))
    (hx : 0 ≤ x) (hb : -1 + x ∈ Icc (-1 : ℝ) 1) :
    log (density (physical (trueParam 1 (-1)) u) (trueParam 1 (-1 + x))) -
      log (density (physical (trueParam 1 (-1)) u) (trueParam 1 (-1))) ≤ 2*u*x := by
  have ht : (-1 : ℝ) ∈ Icc (-1 : ℝ) 1 := by norm_num
  have h₀ : trueParam 1 (-1) ∈ domain := ⟨one_pos, ⟨by norm_num [trueParam], le_rfl⟩, ht⟩
  have h₁ : trueParam 1 (-1 + x) ∈ domain := ⟨one_pos, ⟨by norm_num [trueParam], le_rfl⟩, hb⟩
  rcases hu.1.eq_or_lt with h | h
  · rw [← h, true_gap one_pos, contact_gap_zero, contact_eq h₁ (Or.inl ⟨rfl, by simp [trueParam]⟩),
      contact_eq h₀ (Or.inl ⟨rfl, by simp [trueParam]⟩)]
    norm_num [trueParam]
  have hu' : u ∈ Ioo (0 : ℝ) 1 := ⟨h, by linarith [hu.2]⟩
  have hpos : 0 < gap 1 (-1) u := by
    simpa using (rpow_pos_of_pos h (1 : ℝ)).trans_le (power_le_gap one_pos ht ⟨h.le, hu'.2⟩)
  have ha := gap_le_power_add one_pos ht (show u ∈ Icc (0 : ℝ) (1/2) from
    ⟨h.le, by linarith [hu.2]⟩)
  rw [rpow_one, one_mul] at ha
  have hc := power_le_gap one_pos hb (show (1/2 : ℝ) ∈ Ico (0 : ℝ) 1 by norm_num)
  rw [rpow_one] at hc
  obtain ⟨v, hv, he⟩ := contact_gap_image (-1 + x) (show (1/2 : ℝ) ∈ Ico (0 : ℝ) 1 by norm_num)
    ⟨hpos.le, by linarith [hu.2]⟩
  have hv' : v ∈ Ioo (0 : ℝ) 1 := by
    refine ⟨hv.1.lt_of_ne ?_, by linarith [hv.2]⟩
    intro heq
    rw [← heq, contact_gap_zero] at he
    linarith
  have huv : u ≤ v := by
    by_contra! hlt
    exact (not_lt_of_ge (no_longer hb hu')) (he ▸ gap_strictMonoOn one_pos (-1 + x) hv' hu' hlt)
  rw [density_on h₀ hu', true_gap one_pos, ← he, ← true_gap one_pos, density_on h₁ hv']
  simpa [FKMLGlobal.weight, trueParam] using
    log_step hu' (by linarith [hu.2]) (show v ∈ Ico u 1 from ⟨huv, hv'.2⟩) hx hb.2

theorem lower_step :
    ∃ C > (0 : ℝ), ∃ δ > (0 : ℝ), ∀ u ∈ Ico (0 : ℝ) δ, ∀ x : ℝ,
      move (trueParam 1 (-1)) (x • slowAxis) ∈ domain →
      residual (trueParam 1 (-1)) (x • slowAxis) u ≤ C*u*|x| := by
  obtain ⟨C, hC, h⟩ := score_linear (-1)
  obtain ⟨δ, hδ, hd⟩ := Metric.eventually_nhds_iff.mp h
  refine ⟨2+C, by positivity, min δ (1 / 6), by positivity, ?_⟩
  intro u hu x hm
  have h₂ := hd (y := u) (by
    rw [Real.dist_eq, sub_zero, abs_of_nonneg hu.1]
    exact (lt_min_iff.mp hu.2).1)
  rw [abs_of_nonneg hu.1] at h₂
  rw [Regular.slow_move] at hm
  have hb : -1 + x ∈ Icc (-1 : ℝ) 1 := hm.2.2
  have hx : 0 ≤ x := by linarith [hb.1]
  have hh := density_step ⟨hu.1, (lt_min_iff.mp hu.2).2⟩ hx hb
  rw [FKMLRegular.residual, real_inner_smul_right, slow_inner, logAt, logAt,
    Regular.slow_move, move_zero, abs_of_nonneg hx]
  linarith! only [hh, mul_le_mul_of_nonneg_left (abs_le.mp h₂).1 hx]

end Asymptotics.FKMLContact
