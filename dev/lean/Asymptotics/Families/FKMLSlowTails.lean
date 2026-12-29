module

public import Asymptotics.Families.FKMLSlowInverse
public import Asymptotics.Families.FKMLSlowResidual
public import Asymptotics.Families.FKMLMixedScore
public import Asymptotics.Families.FKMLContactRegularScore
import all Asymptotics.Families.FKMLRegularUpper
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Relative quadratic bounds for slow FKML shape changes

## Deviations
Issues #114 and #142. Location, scale and the left shape in (½, 1] are fixed.
The upper bound applies to any nearby competitor of positive density.
The two-sided bound uses a probability-dependent radius.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ioc (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
include hs ha hb

theorem slow_quadratic_tails {c : ℝ} (hc : 0 < c) (hbc : q.2.2 < c) :
    ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, p ∉ core d → ∀ x : ℝ,
      |x| * |powerWeight c c 100 p| < 1 →
      |residual q (x • slowAxis) p| ≤ x ^ 2 * powerWeight c c 100 p ^ 2 := by
  obtain ⟨d, hd, H⟩ := slow_ready_tails ha hb hc hbc
  refine ⟨d, hd, ?_⟩
  intro p hp hnot x hx
  have hm := lt_min hp.1 (sub_pos.mpr hp.2)
  have hw := (weight_range hp hc).1.trans (le_abs_self _)
  rw [rpow_neg hm.le, ← div_eq_mul_inv] at hw
  have h := mul_le_mul_of_nonneg_left hw (abs_nonneg x)
  rw [← mul_div_assoc, mul_comm |x|, mul_div_assoc] at h
  have ht : ‖x • slowAxis‖ / min p (1 - p) ^ c ≤ 1 / 100 := by
    rw [norm_smul, norm_slowAxis, mul_one, norm_eq_abs]
    linarith only [h, hx]
  have hr := slow_residual hs ha hb hp (rpow_pos_of_pos hm c) (H p hp hnot)
    (x • slowAxis) (by simp [slowAxis]) (by simp [slowAxis]) (by simp [slowAxis]) ht
  rw [norm_smul, norm_slowAxis, mul_one, norm_eq_abs] at hr
  have hsq := pow_le_pow_left₀ (by positivity) h 2
  rw [mul_pow, mul_pow, sq_abs, sq_abs] at hsq
  linarith only [hr, hsq, sq_nonneg (|x| / min p (1 - p) ^ c)]

end Asymptotics.FKMLRegular
