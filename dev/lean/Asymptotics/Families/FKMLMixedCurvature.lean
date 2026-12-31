module

public import Asymptotics.Families.FKMLMixedJoint
public import Asymptotics.Families.FKMLFractionalRemainder
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# FKML curvature and clearance at a finite opposite endpoint

## Deviations
Issue #114. Both shapes are strictly between zero and one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face Asymptotics.FKMLRegular
open Asymptotics.FKMLFractionalDensity (curvature)
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

private theorem piece {a x : ℝ} (ha : a ∈ Ioo (0 : ℝ) 1) (hx : 0 < x) :
    2 * ((1-a)*x^(a-2))^2 ≤ (1-a)*(2-a)*x^(a-3)*x^(a-1) := by
  rw [mul_pow, ← rpow_mul_natCast hx.le, mul_assoc ((1-a)*(2-a)), ← rpow_add hx]
  push_cast
  rw [show (a-2)*2 = a-3+(a-1) by ring, ← mul_assoc]
  exact mul_le_mul_of_nonneg_right (by nlinarith [ha.1,ha.2]) (by positivity)

theorem curvature_neg (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : curvature t r p < 0 := by
  have ht0 := ht.1
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ha := sub_pos.mpr ht.2
  have hb := sub_pos.mpr hr.2
  have hc : 0 < 2-t := by linarith
  have hd : 0 < 2-r := by linarith
  unfold curvature FKMLFractionalDensity.score
  rw [sub_neg, div_pow, mul_pow, ← pow_mul, ← mul_div_assoc, div_lt_div_iff₀
    (by positivity) (by positivity)]
  let D := p^(t-1) + (1-p)^(r-1)
  have he : 2 * ((1-t)*p^(t-2) - (1-r)*(1-p)^(r-2))^2 <
      ((1-t)*(2-t)*p^(t-3) + (1-r)*(2-r)*(1-p)^(r-3))*D := by
    unfold D
    nlinarith only [piece ht hx, piece hr hy,
      show 0 < ((1-t)*p^(t-2))*((1-r)*(1-p)^(r-2)) by positivity,
      show 0 ≤ (1-t)*(2-t)*p^(t-3)*(1-p)^(r-1) by positivity,
      show 0 ≤ (1-r)*(2-r)*(1-p)^(r-3)*p^(t-1) by positivity]
  convert mul_lt_mul_of_pos_right he (show 0 < t^2*D^3 by unfold D; positivity) using 1
  unfold D
  ring

theorem curvature_nonpos (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : curvature t r p ≤ 0 :=
  (curvature_neg ht hr hp).le

private theorem piece_upper {a x D : ℝ} (ha : a ∈ Ioo (0 : ℝ) 1) (hx : 0 < x)
    (hd : x ^ (a - 1) ≤ D) :
    (1-a)*(2-a)*x^(a-3) ≤ 2 * (x^(-a))^2 * D^3 := by
  calc
    _ ≤ 2 * x^(a-3) := mul_le_mul_of_nonneg_right (by nlinarith [ha.1,ha.2]) (by positivity)
    _ = 2 * (x^(-a))^2 * (x^(a-1))^3 := by
      rw [mul_assoc, ← rpow_mul_natCast hx.le, ← rpow_mul_natCast hx.le, ← rpow_add hx]
      push_cast
      ring_nf
    _ ≤ _ := by gcongr

theorem curvature_lower_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hl : 1 / 2 ≤ p) :
    -(32 + 8 * ((1-p)^(-r))^2) ≤ curvature t r p := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ha : p ^ (-t) ≤ 2 := by
    apply (rpow_le_rpow_of_exponent_ge hx hp.2.le (show (-1 : ℝ) ≤ -t by linarith [ht.2])).trans
    rw [rpow_neg_one, inv_le_iff_one_le_mul₀ hx]; linarith
  let D := p^(t-1) + (1-p)^(r-1)
  have hd : 0 < D := by unfold D; positivity
  have hu := add_le_add
    (piece_upper ⟨ht0,ht.2⟩ hx (show p^(t-1) ≤ D from le_add_of_nonneg_right (by positivity)))
    (piece_upper hr hy (show (1-p)^(r-1) ≤ D from le_add_of_nonneg_left (by positivity)))
  rw [curvature, neg_le_sub_iff_le_add]
  apply le_add_of_nonneg_of_le (by positivity)
  rw [div_le_iff₀ (by positivity)]
  apply hu.trans
  rw [← add_mul, ← mul_assoc]
  apply mul_le_mul_of_nonneg_right _ (by positivity)
  nlinarith [mul_le_mul_of_nonneg_left (show 1/4 ≤ t^2 by nlinarith [ht.1])
    (show 0 ≤ 32 + 8 * ((1-p)^(-r))^2 by positivity), pow_le_pow_left₀
      (by positivity) ha 2]

theorem curvature_lower (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hl : 1 / 2 ≤ p) :
    -(32 + 8 * ((1-p)^(-r))^2) ≤ curvature t r p :=
  curvature_lower_closed ⟨ht.1.le, ht.2⟩ hr hp hl

/-- When moving towards the opposite endpoint, preserve half its true gap. -/
theorem guard_opposite_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) (1 / 2))
    {v : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) (hv : v ∈ Ioo (0 : ℝ) 1) (hl : 1 / 2 ≤ v)
    (hh : gap t r v - gap t r p ≤ (1 - p) ^ r / 2) :
    (1-v)^(-r) ≤ 6 * (1-p)^(-r) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 := hr.1
  have hy := sub_pos.mpr hv.2
  have hx := sub_pos.mpr hp.2
  have hrt : r ≤ t := by linarith [hr.2,ht.1]
  have hid : t * (gap r t (1-p) - gap r t (1-v)) = r * (gap t r v - gap t r p) := by
    simp only [gap, FKMLWindows.opposite, ite_eq_right hr0.ne', ite_eq_right ht0.ne',
      sub_sub_cancel]
    field_simp
    ring
  have hb : gap r t (1-p) - gap r t (1-v) ≤ (1-p)^r / 2 := by
    apply le_of_mul_le_mul_left _ ht0
    rw [hid]
    exact (mul_le_mul_of_nonneg_left hh hr0.le).trans
      (mul_le_mul_of_nonneg_right hrt (by positivity))
  have ht' : t ∈ Icc (-1 : ℝ) 1 := ⟨by linarith,ht.2.le⟩
  have h₁ := power_le_gap hr0 ht' (p := 1-p) ⟨hx.le,by linarith [hp.1]⟩
  have h₂ := gap_le_power_add hr0 ht' (p := 1-v) ⟨hy.le,by linarith⟩
  rw [rpow_neg hy.le, rpow_neg hx.le, ← div_eq_mul_inv, inv_le_iff_one_le_mul₀ (by positivity),
    div_mul_eq_mul_div, le_div_iff₀ (by positivity)]
  nlinarith [self_le_rpow_of_le_one hy.le (by linarith) (show r ≤ 1 by linarith [hr.2]), hr.2]

theorem guard_opposite (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (0 : ℝ) (1 / 2))
    {v : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1) (hv : v ∈ Ioo (0 : ℝ) 1) (hl : 1 / 2 ≤ v)
    (hh : gap t r v - gap t r p ≤ (1 - p) ^ r / 2) :
    (1-v)^(-r) ≤ 6 * (1-p)^(-r) :=
  guard_opposite_closed ⟨ht.1.le, ht.2⟩ hr hp hv hl hh

end Asymptotics.FKMLMixed
