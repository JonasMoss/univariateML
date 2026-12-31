module

public import Asymptotics.Families.FKMLJointGainBound
public import Asymptotics.Families.FKMLDoubleOracle
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Removing the endpoint singularities at the double-critical truth

## Deviations
Issue #142. Both shapes are fixed at one half. The smooth remainder
is controlled uniformly up to either end of the open support.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Asymptotics.FKMLFractional
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)

def residual (x : ℝ) := -3 + (1-x)*x/(2-x^2)

private theorem algebra {a b : ℝ} (hs : a^2+b^2 = 1) :
    (1-b + a) * (1+b-a) = 2*a*b ∧ 2-(a-b)^2 = (a+b)^2 := by
  constructor <;> linarith

theorem score_formula {p : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) :
    FKMLFractional.endpointScore c c p = 2 / gap c c p + residual (gap c c p - 1) := by
  let a := √p
  let b := √(1-p)
  have ha : 0 < a := sqrt_pos.mpr hp.1
  have hb : 0 < b := sqrt_pos.mpr (sub_pos.mpr hp.2)
  have hs : a^2+b^2 = 1 := by
    rw [show a^2 = p from sq_sqrt hp.1.le,show b^2 = 1-p from sq_sqrt (by linarith [hp.2])]
    ring
  have hg : gap c c p = 1-b+a := by
    unfold gap FKMLWindows.opposite
    norm_num [← sqrt_eq_rpow]
    unfold a b
    ring
  have hpow {x : ℝ} (hx : 0 < x) :
      x^(c-1) = (√x)⁻¹ ∧ x^(c-2) = ((√x)^3)⁻¹ := by
    rw [show c-1 = -c by norm_num,show c-2 = -(c*(3:ℕ)) by norm_num,
      rpow_neg hx.le,rpow_neg hx.le,rpow_mul_natCast hx.le,sqrt_eq_rpow]
    exact ⟨rfl,rfl⟩
  obtain ⟨h₁,h₂⟩ := hpow hp.1
  obtain ⟨h₃,h₄⟩ := hpow (sub_pos.mpr hp.2)
  have H : FKMLFractionalDensity.score c c p =
      -2*(a-b)/(2*a*b) + (a-b)/(a+b)^2 := by
    unfold FKMLFractionalDensity.score
    rw [h₁,h₂,h₃,h₄]
    change ( (1-c)*(a^3)⁻¹ - (1-c)*(b^3)⁻¹ ) / (c*(a⁻¹+b⁻¹)^2) = _
    rw [inv_add_inv ha.ne' hb.ne']
    field_simp
    ring
  obtain ⟨hu,hv⟩ := algebra hs
  have hd : 0 < 1-b+a := hg ▸ (gap_inside (by norm_num : 0 < c) (by norm_num) hp).1
  have he : 0 < 1+b-a := pos_of_mul_pos_right (hu.symm ▸ (by positivity : 0 < 2*a*b)) hd.le
  unfold FKMLFractional.endpointScore residual
  rw [H,hg,show 1-b+a-1 = a-b by ring,hv,← hu,
    show 1+c/c-(1-b+a) = 1+b-a by ring]
  field_simp
  ring

theorem gap_unit {p : ℝ} (hp : p ∈ Ioo (0:ℝ) 1) : |gap c c p - 1| ≤ 1 := by
  have h := gap_inside (by norm_num : 0 < c) (by norm_num : 0 < c) hp
  rw [abs_le]
  constructor <;> linarith [h.1,h.2]

private theorem denom {x : ℝ} (hx : |x| ≤ 1) : 1 ≤ 2-x^2 := by
  nlinarith [sq_abs x,abs_nonneg x]

theorem residual_bound {x : ℝ} (hx : |x| ≤ 1) : |residual x| ≤ 5 := by
  have h := denom hx
  have hp : 0 < 2-x^2 := by linarith
  unfold residual
  rw [abs_le]
  constructor
  · rw [← sub_le_iff_le_add',le_div_iff₀ hp]
    nlinarith [(abs_le.mp hx).1]
  · rw [← le_sub_iff_add_le',div_le_iff₀ hp]
    nlinarith [(abs_le.mp hx).2]

theorem residual_diff {x y : ℝ} (hx : |x| ≤ 1) (hy : |y| ≤ 1) :
    |residual x - residual y| ≤ 7 * |x-y| := by
  have hx' := denom hx
  have hy' := denom hy
  have ha : 0 < 2-x^2 := by linarith
  have hb : 0 < 2-y^2 := by linarith
  have he : residual x - residual y =
      (2-2*x-2*y+x*y)*(x-y)/((2-x^2)*(2-y^2)) := by
    unfold residual
    field_simp
    ring
  have hu : |x*y| ≤ 1 := by rw [abs_mul]; exact (mul_le_of_le_one_left (abs_nonneg _) hx).trans hy
  have hw : |2-2*x-2*y+x*y| ≤ 7 := by
    rw [abs_le] at *
    constructor <;> linarith
  rw [he,abs_div,abs_mul,abs_of_pos (mul_pos ha hb)]
  exact (div_le_self (by positivity) (one_le_mul_of_one_le_of_one_le hx' hy')).trans
    (mul_le_mul_of_nonneg_right hw (abs_nonneg _))

end Asymptotics.FKMLDouble
