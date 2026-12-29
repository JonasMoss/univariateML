module

public import Asymptotics.Families.FKMLRegularWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Empirical logarithmic weights at both FKML endpoints

Issue #142. A single integrable power dominates both the opposite
distance weight and the left weight with exponent three quarters.
The remaining quarter power is bounded by the cube root of the sum.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def W (p : ℝ) := (1+|log p|+|log (1-p)|)^2

private def envelope (d p : ℝ) := p^(-d)+(1-p)^(-d)

variable {d b p t : ℝ}

private theorem envelope_min (hp : p ∈ Ioo (0:ℝ) 1) :
    (min p (1-p))^(-d) ≤ envelope d p := by
  have := hp.1
  have := sub_pos.mpr hp.2
  unfold envelope
  rcases min_choice p (1-p) with h|h <;> rw [h] <;> linarith
    [rpow_pos_of_pos hp.1 (-d),rpow_pos_of_pos (sub_pos.mpr hp.2) (-d)]

private theorem weighted_power (h : b < d) (hp : p ∈ Ioo (0:ℝ) 1) :
    W p*(min p (1-p))^(-b) ≤ (1+2/((d-b)/2))^2*envelope d p := by
  let x := min p (1-p)
  let a := (d-b)/2
  have ha : 0 < a := half_pos (sub_pos.mpr h)
  have hx : 0 < x := lt_min hp.1 (sub_pos.mpr hp.2)
  have hx' : x ≤ 1 := (min_le_left _ _).trans hp.2.le
  have hlog {y : ℝ} (hy : x ≤ y) (hy' : y ≤ 1) : |log y| * x^a ≤ 1/a := by
    have hh := abs_log_mul_self_rpow_lt x a hx hx' ha
    rw [abs_mul,abs_of_pos (rpow_pos_of_pos hx _)] at hh
    apply le_trans _ hh.le
    apply mul_le_mul_of_nonneg_right _ (by positivity)
    rw [abs_of_nonpos (log_nonpos hx.le hx'),abs_of_nonpos (log_nonpos (hx.le.trans hy) hy')]
    exact neg_le_neg (log_le_log hx hy)
  have hh : (1+|log p|+|log (1-p)|)*x^a ≤ 1+2/a := by
    rw [show 2/a = 1/a+1/a by ring]
    linarith [hlog (min_le_left p (1-p)) hp.2.le,
      hlog (min_le_right p (1-p)) (sub_le_self _ hp.1.le),rpow_le_one hx.le hx' ha.le]
  apply le_trans _ (mul_le_mul_of_nonneg_left (envelope_min hp) (sq_nonneg _))
  have hq := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (by positivity) hh 2)
    (rpow_nonneg hx.le (-d))
  rw [mul_pow,mul_assoc,← rpow_two (x^a),← rpow_mul hx.le,← rpow_add hx,
    show a*2+ -d = -b by unfold a;ring] at hq
  exact hq

private theorem envelope_bounds (ht : t ∈ Ico (1/2:ℝ) 1) (hb : max t (3/4) ≤ b) (h : b < d)
    (hp : p ∈ Ioo (0:ℝ) 1) :
    W p*(1+(gap t 1 (1-p))⁻¹) ≤ 2*(1+2/((d-b)/2))^2*envelope d p ∧
    W p/p ≤ (1+2/((d-b)/2))^2*envelope d p*(envelope d p)^((1:ℝ)/3) := by
  let x := min p (1-p)
  have ht₀ : 0 < t := by linarith [ht.1]
  have hb₀ := (le_max_left _ _).trans hb
  have hb₁ := (le_max_right _ _).trans hb
  have hx : 0 < x := lt_min hp.1 (sub_pos.mpr hp.2)
  have hx' : x ≤ 1 := (min_le_left _ _).trans hp.2.le
  have hp₀ := hp.1
  have hq := sub_pos.mpr hp.2
  have hw : 0 ≤ W p := sq_nonneg _
  have h₁ : 1 ≤ x^(-b) := one_le_rpow_of_pos_of_le_one_of_nonpos hx hx' (by linarith)
  have h₂ : (gap t 1 (1-p))⁻¹ ≤ x^(-b) := by
    rw [rpow_neg hx.le]
    apply inv_anti₀ (rpow_pos_of_pos hx _)
    apply le_trans _ (power_le_gap ht₀ (r:=1) ⟨by norm_num,le_rfl⟩ ⟨hq.le,sub_lt_self _ hp.1⟩)
    exact (rpow_le_rpow_of_exponent_ge hx hx' hb₀).trans
      (rpow_le_rpow hx.le (min_le_right _ _) ht₀.le)
  have hg := weighted_power h hp
  constructor
  · apply (mul_le_mul_of_nonneg_left (add_le_add h₁ h₂) hw).trans
    linarith only [hg]
  have hp' : p⁻¹ ≤ x^(-b)*(envelope d p)^((1:ℝ)/3) := by
    have he := rpow_le_rpow (rpow_nonneg hx.le _) (envelope_min (d:=d) hp)
      (by norm_num : (0:ℝ) ≤ 1/3)
    apply le_trans _ (mul_le_mul_of_nonneg_left he (by positivity))
    rw [← rpow_mul hx.le,← rpow_add hx,← rpow_neg_one]
    exact (rpow_le_rpow_of_nonpos hx (min_le_left _ _) (by norm_num)).trans
      (rpow_le_rpow_of_exponent_ge hx hx' (by linarith))
  rw [div_eq_mul_inv]
  apply (mul_le_mul_of_nonneg_left hp' hw).trans
  rw [← mul_assoc]
  exact mul_le_mul_of_nonneg_right hg (rpow_nonneg (by unfold envelope;positivity) _)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)

theorem envelope_sum (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∃ B > (0:ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      (∑ j ∈ Finset.range n, W (s.obs j w)*(1+(gap t 1 (1-s.obs j w))⁻¹)) ≤ B*n ∧
      (∑ j ∈ Finset.range n, W (s.obs j w)/(s.obs j w)) ≤ B*(n:ℝ)^((4:ℝ)/3) := by
  let b := max t (3/4)
  obtain ⟨d,hbd,hd⟩ := exists_between (show b < 1 from max_lt ht.2 (by norm_num))
  let C := (1+2/((d-b)/2))^2
  let M := |∫ p, envelope d p ∂unitLaw|+1
  have hC : 0 < C := by have := sub_pos.mpr hbd; unfold C; positivity
  have hM : 0 < M := by unfold M; positivity
  have hi : Integrable (fun p : ℝ ↦ p^(-d)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by linarith)
  have he : Integrable (envelope d) unitLaw := hi.add (reflection.integrable_comp_of_integrable hi)
  have hlim := s.empiricalMean_tendsto_ae (show Measurable (envelope d) by unfold envelope;fun_prop) he
  refine ⟨max (2*C*M) (C*M*M^((1:ℝ)/3)),lt_max_of_lt_left (by positivity),?_⟩
  filter_upwards [hlim,sample_interior s] with w hw hp
  have hlt : (∫ p, envelope d p ∂unitLaw) < M := by
    unfold M
    linarith [le_abs_self (∫ p, envelope d p ∂unitLaw)]
  filter_upwards [hw.eventually_lt_const hlt,eventually_gt_atTop 0] with n hn hn'
  have hn₀ : 0 < (n:ℝ) := by positivity
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn₀,mul_comm (n:ℝ)] at hn
  have hs (j) : 0 ≤ envelope d (s.obs j w) := by
    have := (hp j).1
    have := sub_pos.mpr (hp j).2
    unfold envelope
    positivity
  have hj (j : ℕ) := envelope_bounds ht le_rfl hbd (hp j)
  constructor
  · apply (Finset.sum_le_sum (fun j _ ↦ (hj j).1)).trans
    rw [← Finset.mul_sum]
    exact (mul_le_mul_of_nonneg_left hn.le (show 0 ≤ 2*C by positivity)).trans
      (by rw [← mul_assoc];exact mul_le_mul_of_nonneg_right (le_max_left _ _) hn₀.le)
  have hb (j : ℕ) (hj' : j ∈ Finset.range n) :
      W (s.obs j w)/(s.obs j w) ≤ C*envelope d (s.obs j w)*(M*n)^((1:ℝ)/3) := by
    have h₁ := Finset.single_le_sum (f:=fun i ↦ envelope d (s.obs i w)) (fun i _ ↦ hs i) hj'
    exact (hj j).2.trans (mul_le_mul_of_nonneg_left
      (rpow_le_rpow (hs j) (h₁.trans hn.le) (by norm_num)) (mul_nonneg hC.le (hs j)))
  apply (Finset.sum_le_sum hb).trans
  rw [← Finset.sum_mul,← Finset.mul_sum]
  apply (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hn.le hC.le)
    (show 0 ≤ (M*n)^((1:ℝ)/3) by positivity)).trans
  apply le_trans _ (mul_le_mul_of_nonneg_right (le_max_right _ _) (by positivity))
  rw [mul_rpow hM.le hn₀.le,show (4:ℝ)/3 = 1+1/3 by norm_num,rpow_add hn₀,rpow_one]
  exact le_of_eq (by ring)

end Asymptotics.FKMLContact
