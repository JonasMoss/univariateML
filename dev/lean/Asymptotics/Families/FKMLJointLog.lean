module

public import Asymptotics.Families.FKMLJointStationary
import all Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform logarithmic bounds for trial FKML quantiles

Use both normalized endpoint gaps to bound the logs of a trial
probability and its complement. At unchanged endpoints this gives a
common envelope in the original probability coordinate.

## Deviations
The shapes are in the open fractional square.
-/

@[expose] public section
noncomputable section
open Real Set Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

variable {a b t r p u x y L : ℝ}

theorem gap_power_sandwich (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : p ≤ gap t r p ∧ gap t r p ≤ 3*p^t := by
  have hp0 := hp.1
  have hv := sub_pos.mpr hp.2
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have h₁ := self_le_rpow_of_le_one hp0.le hp.2.le ht.2.le
  have h₂ := self_le_rpow_of_le_one hv.le (show 1-p ≤ 1 by linarith) hr.2.le
  refine ⟨h₁.trans (power_le_gap ht0 ⟨by linarith,hr.2.le⟩ ⟨hp0.le,hp.2⟩),?_⟩
  rw [gap,FKMLWindows.opposite,ite_eq_right hr0.ne',← mul_div_assoc,
    ← le_sub_iff_add_le',div_le_iff₀ hr0]
  nlinarith [ht.2,hr.1]

theorem complementary_gap (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (p : ℝ) : 1+t/r = gap t r p + t/r * gap r t (1-p) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  simp only [gap, FKMLWindows.opposite,ite_eq_right hr0.ne',ite_eq_right ht0.ne',
    sub_sub_cancel]
  field_simp
  ring

theorem trial_gaps (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hx : 0 < x) (hy : 0 < y) (hL : L = x + t / r * y) :
    let p := trialProb L x a b
    p ∈ Ioo (0:ℝ) 1 ∧ gap a b p = (1+a/b)*x/L ∧
      gap b a (1-p) = ((1+b/a)*(t/r))*y/L := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hL0 : 0 < L := by rw [hL]; positivity
  obtain ⟨hp,hg⟩ := trial_eq ha0 hb0 hL0 (show x ∈ Ioo 0 L from
    ⟨hx,by rw [hL]; exact lt_add_of_pos_right _ (by positivity)⟩)
  refine ⟨hp,hg,?_⟩
  rw [gap_reflect ha0 hb0 hL0 hg,show L-x=t/r*y by rw [hL]; ring,mul_assoc]

private theorem one_log {k : ℝ} (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hx : 0 < x) (hL : L ∈ Ioc (0 : ℝ) 6)
    (hk : 1 / 2 ≤ k) (hg : gap a b p = k * x / L) : |log p| ≤ 16-2*log x := by
  have hk0 : 0 < k := by linarith
  have hl := hL.1
  have h := log_le_log (div_pos (mul_pos hk0 hx) hl)
    (hg.symm.trans_le (gap_power_sandwich ha hb hp).2)
  rw [log_div (by positivity) hl.ne', log_mul hk0.ne' hx.ne',log_mul (by norm_num)
    (rpow_pos_of_pos hp.1 _).ne',log_rpow hp.1] at h
  have h₁ := log_le_sub_one_of_pos (inv_pos.mpr hk0)
  rw [log_inv] at h₁
  have h₂ : k⁻¹ ≤ 2 := by rw [← one_div,div_le_iff₀ hk0]; linarith
  have hp' := log_nonpos hp.1.le hp.2.le
  rw [abs_of_nonpos hp']
  nlinarith [ha.1,log_le_sub_one_of_pos (by norm_num : (0:ℝ)<3), log_le_sub_one_of_pos hl,hL.2]

theorem trial_log_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1)
    (hx : 0 < x) (hy : 0 < y) (hL : L = x + t / r * y) (hL' : L ≤ 6) :
    let p := trialProb L x a b
    |log p| + |log (1-p)| ≤ 32-2*log x-2*log y := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have ha0 : 0 < a := by linarith [ha.1]
  have hb0 : 0 < b := by linarith [hb.1]
  have hl : L ∈ Ioc (0:ℝ) 6 := ⟨by rw [hL]; positivity,hL'⟩
  obtain ⟨hp,hg,hg'⟩ := trial_gaps ht hr ha hb hx hy hL
  have hk : 1/2 ≤ (1+b/a)*(t/r) := by
    exact ((le_div_iff₀ hr0).mpr (by linarith [ht.1,hr.2] : 1/2*r ≤ t)).trans
      (le_mul_of_one_le_left (by positivity) (le_add_of_nonneg_right (by positivity)))
  have hh := one_log ha hb hp hx hl (by linarith [div_pos ha0 hb0]) hg
  have hi := one_log hb ha ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩ hy hl hk hg'
  dsimp only
  linarith

theorem unshifted_log_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (ha : a ∈ Ioo (1 / 2 : ℝ) 1) (hb : b ∈ Ioo (1 / 2 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1) :
    let p := trialProb (1+t/r) (gap t r u) a b
    |log p| + |log (1-p)| ≤ 64*(1+|log u|+|log (1-u)|) := by
  have h₁ := (gap_power_sandwich ht hr hu).1
  have h₂ := (gap_power_sandwich hr ht
    (show 1-u ∈ Ioo (0:ℝ) 1 from ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩)).1
  have hr0 : 0 < r := by linarith [hr.1]
  have hl : 1+t/r ≤ 6 := by rw [add_comm,← le_sub_iff_add_le,div_le_iff₀ hr0]; linarith [hr.1,ht.2]
  have h := trial_log_bound ht hr ha hb (hu.1.trans_le h₁) ((sub_pos.mpr hu.2).trans_le h₂)
    (complementary_gap ht hr u) hl
  dsimp only
  linarith [log_le_log hu.1 h₁,log_le_log (sub_pos.mpr hu.2) h₂,
    neg_le_abs (log u),neg_le_abs (log (1-u)),abs_nonneg (log u),abs_nonneg (log (1-u))]

end Asymptotics.FKMLJoint
