module

public import Asymptotics.Families.FKMLContactLeftScore
import all Asymptotics.Families.FKMLContactLeftScore
import all Asymptotics.Families.FKMLRegularShape
import Mathlib.Tactic

set_option linter.style.header false

/-! # Upper bounds for the FKML score near left contact, issue #142

The velocity vanishes at the opposite endpoint, compensating for its
location score. The remaining logarithm only grows near left contact.
-/

public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {q : Chart} {a b p : ℝ}

theorem left_score_upper (ha : a ∈ Icc (1/2:ℝ) 1) (hb : b ∈ Icc (-1:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) : leftScore a b p ≤ 5*|log p| := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ha0 : 0 < a := by linarith [ha.1]
  have ht : tail a p ≤ 2*(1-p) := by
    rw [tail,ite_eq_right ha0.ne',div_le_iff₀ ha0]
    linarith only [self_le_rpow_of_le_one hx.le hp.2.le ha.2,
      mul_le_mul_of_nonneg_left ha.1 hy.le]
  have hv : velocity a p ≤ |log p| * (2*(1-p)) :=
    (le_abs_self _).trans ((FKMLRegular.velocity_bound hp a).trans
      (mul_le_mul_of_nonneg_left ht (abs_nonneg _)))
  have hl : 0 ≤ contribution a b p := by
    have := sub_nonneg.mpr ha.2
    unfold contribution
    positivity
  have hr : contribution b a (1-p) ≤ 2*(1-p)⁻¹ := by
    rcases hb.2.eq_or_lt with he|he
    · simp only [he,contribution,sub_self,zero_mul,zero_div]
      positivity
    apply (le_abs_self _).trans
    apply (contribution_bound he ⟨hy,sub_lt_self _ hx⟩).trans
    rw [← rpow_neg_one]
    exact mul_le_mul (by linarith [hb.1])
      (rpow_le_rpow_of_exponent_ge hy (sub_le_self _ hx.le) (by linarith))
      (by positivity) (by norm_num)
  have h₁ : p^(a-1)*log p*displacement a b p ≤ |log p| := by
    unfold displacement
    rw [mul_neg,← neg_mul,← div_eq_mul_inv,div_le_iff₀ (by positivity)]
    have hh := mul_le_mul_of_nonneg_left (neg_le_abs (log p)) (rpow_pos_of_pos hx (a-1)).le
    linarith only [hh,mul_nonneg (abs_nonneg (log p)) (rpow_pos_of_pos hy (b-1)).le]
  have h₂ : velocity a p * locationScore a b p ≤ 4*|log p| := by
    apply (mul_le_mul_of_nonneg_left ((sub_le_self _ hl).trans hr) (left_velocity ha.1 hp).1).trans
    apply (mul_le_mul_of_nonneg_right hv (by positivity : 0 ≤ 2*(1-p)⁻¹)).trans_eq
    field_simp
    ring
  rw [leftScore]
  linarith only [h₁,h₂]

theorem left_log_clearance (hq : q ∈ domain) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    (hp : p ∈ Ioo (0:ℝ) 1) {d : ℝ} (hd : 0 < d)
    (hle : d ≤ physical q p - (q.1.1-q.1.2/q.2.1)) :
    |log p| ≤ 50*(1+|log d|) := by
  obtain ⟨_,h⟩ := left_distance hq hs ha hp
  have hm : p^(-q.2.1) ≤ 24*max 1 d⁻¹ := by
    apply h.trans
    linarith only [le_max_left (1:ℝ) d⁻¹,le_max_right (1:ℝ) d⁻¹,inv_anti₀ hd hle]
  have hh : log (max 1 d⁻¹) ≤ |log d| := by
    rcases le_total 1 d⁻¹ with h'|h'
    · rw [max_eq_right h',log_inv]
      exact neg_le_abs _
    rw [max_eq_left h',log_one]
    exact abs_nonneg _
  have hx := log_le_log (rpow_pos_of_pos hp.1 _) hm
  rw [log_rpow hp.1,log_mul (by norm_num) (by positivity)] at hx
  rw [abs_of_nonpos (log_nonpos hp.1.le hp.2.le)]
  linarith only [hx,hh,log_le_sub_one_of_pos (by norm_num : (0:ℝ) < 24),
    mul_le_mul_of_nonpos_right ha (log_nonpos hp.1.le hp.2.le),abs_nonneg (log d)]

theorem left_log_distance (hq : q ∈ domain) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    (hp : p ∈ Ioo (0:ℝ) 1) :
    |log p| ≤ 50*(1+|log (physical q p - (q.1.1-q.1.2/q.2.1))|) :=
  left_log_clearance hq hs ha hp (left_distance hq hs ha hp).1 le_rfl

end Asymptotics.FKMLContact
