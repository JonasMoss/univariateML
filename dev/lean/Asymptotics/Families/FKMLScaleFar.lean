module

public import Asymptotics.Families.FKMLMixedDrift
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML far-tail score and curvature

## Deviations
Issue #114. The opposite shape lies in the closed interval from −1 to zero.
The polynomial bound in the gap is used only for the logarithmic tail.
-/

@[expose] public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional
open Asymptotics.FKMLFractionalDensity (curvature)
namespace Asymptotics.FKMLMixed

local notation "A" => FKMLFractionalDensity.score

variable {t r p : ℝ}

private theorem tail_decay (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hl : 1 / 2 ≤ p) :
    (1 - p)^r * |A t r p| ≤ 12 ∧
    ((1 - p)^r)^2 * |curvature t r p| ≤ 376 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hy' : 1-p ≤ 1 := by linarith
  have h₁ : 0 < 1-t := by linarith [ht.2]
  have h₂ : 0 < 1-r := by linarith [hr.2]
  have h₃ : 0 < 2-t := by linarith
  have h₄ : 0 < 2-r := by linarith
  let D := p ^ (t-1) + (1-p) ^ (r-1)
  have hd : (1-p) ^ (r-1) ≤ D := le_add_of_nonneg_left (by positivity)
  have hu : p ^ (t-2) ≤ 4 := by
    apply (rpow_le_rpow_of_exponent_ge hx hp.2.le (show -(2 : ℝ) ≤ t-2 by linarith)).trans
    rw [rpow_neg hx.le, rpow_ofNat, inv_le_iff_one_le_mul₀ (by positivity)]
    nlinarith
  have hv : p ^ (t-3) ≤ 8 := by
    apply (rpow_le_rpow_of_exponent_ge hx hp.2.le (show -(3 : ℝ) ≤ t-3 by linarith)).trans
    rw [rpow_neg hx.le, rpow_ofNat, inv_le_iff_one_le_mul₀ (by positivity)]
    have := pow_le_pow_left₀ (by norm_num) hl 3
    linarith
  have hq : (1-p)^r * (1-p)^(r-2) ≤ D^2 := by
    apply le_trans _ (pow_le_pow_left₀ (by positivity) hd 2)
    rw [← rpow_add hy, ← rpow_mul_natCast hy.le]
    push_cast
    ring_nf
    exact le_rfl
  have hq' : ((1-p)^r)^2 * (1-p)^(r-3) ≤ D^3 := by
    apply le_trans _ (pow_le_pow_left₀ (by positivity) hd 3)
    rw [← rpow_mul_natCast hy.le, ← rpow_add hy, ← rpow_mul_natCast hy.le]
    push_cast
    ring_nf
    exact le_rfl
  have hs : (1-p)^r * |A t r p| ≤ 12 := by
    have h := one_le_rpow_of_pos_of_le_one_of_nonpos hy hy' (show r-2 ≤ 0 by linarith)
    have hn : |(1-t)*p^(t-2) - (1-r)*(1-p)^(r-2)| ≤ 6*(1-p)^(r-2) := by
      apply (abs_sub _ _).trans
      rw [abs_of_nonneg (by positivity), abs_of_nonneg (by positivity)]
      nlinarith [hr.1]
    rw [FKMLFractionalDensity.score, abs_div,
      abs_of_pos (show 0 < t * (p^(t-1)+(1-p)^(r-1))^2 by positivity),
      ← mul_div_assoc, div_le_iff₀ (by positivity)]
    apply (mul_le_mul_of_nonneg_left hn (by positivity : 0 ≤ (1-p)^r)).trans
    change _ ≤ 12 * (t * D^2)
    linarith only [hq, mul_le_mul_of_nonneg_right ht.1.le (sq_nonneg D)]
  refine ⟨hs, ?_⟩
  have hn : (1-t)*(2-t)*p^(t-3) + (1-r)*(2-r)*(1-p)^(r-3) ≤ 22 * (1-p)^(r-3) := by
    calc
      _ ≤ (1 : ℝ)*2*8 + 2*3*(1-p)^(r-3) := by
        gcongr <;> linarith [hr.1]
      _ ≤ _ := by
        linarith [one_le_rpow_of_pos_of_le_one_of_nonpos hy hy' (show r-3 ≤ 0 by linarith)]
  unfold curvature
  apply (mul_le_mul_of_nonneg_left (abs_sub _ _) (sq_nonneg _)).trans
  rw [abs_of_nonneg (by positivity), abs_of_nonneg (by positivity), mul_add]
  refine (add_le_add (show _ ≤ (288 : ℝ) from ?_) (show _ ≤ (88 : ℝ) from ?_)).trans
    (by norm_num)
  · have he := pow_le_pow_left₀ (by positivity) hs 2
    rw [mul_pow, sq_abs] at he
    linarith only [he]
  rw [← mul_div_assoc, div_le_iff₀ (by positivity)]
  apply (mul_le_mul_of_nonneg_left hn (sq_nonneg ((1-p)^r))).trans
  change _ ≤ 88 * (t^2 * D^3)
  linarith only [hq', mul_le_mul_of_nonneg_right
    (show 1/4 ≤ t^2 by nlinarith [ht.1]) (show 0 ≤ D^3 by unfold D; positivity)]

private theorem gap_comp (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    1 + gap t r p ≤ (1 - p)^r * ((2 + 1 / (-r)) * (1 + (if r = 0 then gap t r p else 0))) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hy' : 1-p ≤ 1 := by linarith
  by_cases h : r = 0
  · subst r
    simp only [rpow_zero, ↓reduceIte, neg_zero, div_zero, add_zero, one_mul]
    have hg := (rpow_pos_of_pos hx t).trans_le
      (power_le_gap ht0 (show (0 : ℝ) ∈ Icc (-1 : ℝ) 1 by constructor <;> norm_num)
        ⟨hx.le, hp.2⟩)
    linarith
  have hr0 := lt_of_le_of_ne hr.2 h
  have hneg := neg_pos.mpr hr0
  rw [ite_eq_right h, add_zero, mul_one]
  unfold gap FKMLWindows.opposite
  rw [ite_eq_right h,
    show (1 - (1 - p)^r) / r = ((1 - p)^r - 1) / (-r) by ring]
  have hq := one_le_rpow_of_pos_of_le_one_of_nonpos hy hy' hr.2
  have hh := mul_le_of_le_one_left
    (div_nonneg (sub_nonneg.mpr hq) hneg.le) ht.2.le
  apply le_trans (add_le_add_right (add_le_add (rpow_le_one hx.le hp.2.le ht0.le) hh) 1)
  rw [mul_add, ← mul_div_assoc, mul_one]
  linarith only [hq, div_le_div_of_nonneg_right (sub_le_self ((1-p)^r) zero_le_one) hneg.le]

/-- One power of the gap for the shift score and two for its slope.
An extra gap factor appears only when the opposite tail is logarithmic. -/
theorem scale_far (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, 1 / 2 ≤ p →
      (1 + gap t r p) * |A t r p| ≤ C * (1 + (if r = 0 then gap t r p else 0)) ∧
      (1 + gap t r p)^2 * |curvature t r p| ≤ C * (1 + (if r = 0 then gap t r p else 0))^2 := by
  let K := 2 + 1 / (-r)
  have hK : 0 < K := add_pos_of_pos_of_nonneg (by norm_num)
    (div_nonneg zero_le_one (neg_nonneg.mpr hr.2))
  refine ⟨max (12 * K) (376 * K^2), by positivity, ?_⟩
  intro p hp hl
  let M := 1 + (if r = 0 then gap t r p else 0)
  have hg := (rpow_pos_of_pos hp.1 t).trans_le
    (power_le_gap (show 0 < t by linarith [ht.1]) ⟨hr.1, by linarith [hr.2]⟩ ⟨hp.1.le, hp.2⟩)
  have hm : 0 < M := by unfold M; split <;> positivity
  have ha : 1 + gap t r p ≤ (1-p)^r * (K*M) := gap_comp ht hr hp
  obtain ⟨hs,hc⟩ := tail_decay ht hr hp hl
  constructor
  · apply (mul_le_mul_of_nonneg_right ha (abs_nonneg _)).trans
    apply le_trans _ (mul_le_mul_of_nonneg_right (le_max_left _ _) hm.le)
    linarith only [mul_le_mul_of_nonneg_right hs (mul_pos hK hm).le]
  apply (mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (by positivity) ha 2) (abs_nonneg _)).trans
  apply le_trans _ (mul_le_mul_of_nonneg_right (le_max_right _ _) (sq_nonneg M))
  linarith only [mul_le_mul_of_nonneg_right hc (sq_nonneg (K*M))]

end Asymptotics.FKMLMixed
