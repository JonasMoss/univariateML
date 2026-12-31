module

public import Asymptotics.Families.FKMLContactStripPower
import Asymptotics.Families.FKMLFastDerivative
import all Asymptotics.Families.FKMLRegularScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # Lower bounds on the FKML score for a shape near contact, issue #142

Only the left contribution to the location score can hurt the lower
bound. Its pole is controlled by distance to the fitted left endpoint.
-/

public section
noncomputable section
open Real Set MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

variable {q : Chart} {a b p : ℝ}

theorem left_log_pos (hp : p ∈ Ioo (0:ℝ) 1) :
    0 < p^(a-1)*log p*displacement a b p := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  exact mul_pos_of_neg_of_neg (mul_neg_of_pos_of_neg (by positivity) (log_neg hp.1 hp.2))
    (by unfold displacement; exact neg_neg_of_pos (by positivity))

theorem left_log_lower (ha : a ∈ Icc (-1:ℝ) 1) (hb : b ∈ Icc (-1:ℝ) 1)
    (hp : p ∈ Icc (1/4:ℝ) (3/4)) :
    1/200 < p^(a-1)*log p*displacement a b p := by
  have hx : 0 < p := by linarith [hp.1]
  have hy : 0 < 1-p := by linarith [hp.2]
  have hl := Strip.power_bound (by norm_num : (0:ℝ) < 1/4) ⟨hp.1,by linarith [hp.2]⟩ ha
  have hr := Strip.power_bound (p:=1-p) (by norm_num : (0:ℝ) < 1/4)
    ⟨by linarith [hp.2],by linarith⟩ hb
  have h := mul_le_mul
    (one_le_rpow_of_pos_of_le_one_of_nonpos hx (by linarith) (sub_nonpos.mpr ha.2))
    (show (1:ℝ)/4 ≤ -log p by linarith [log_le_sub_one_of_pos hx,hp.2])
    (by norm_num) (by positivity)
  unfold displacement
  rw [mul_neg,← neg_mul,← div_eq_mul_inv,lt_div_iff₀ (by positivity)]
  linarith

private theorem left_velocity (ha : 1/2 ≤ a) (hp : p ∈ Ioo (0:ℝ) 1) :
    velocity a p ∈ Icc (0:ℝ) 4 := by
  have ha0 : 0 < a := by linarith
  constructor
  · obtain ⟨z,hz,he⟩ := exists_hasDerivAt_eq_slope (velocity a)
      (fun z ↦ z^(a-1)*log z) hp.2
      (fun u hu ↦ (velocity_deriv ⟨hp.1.trans_le hu.1,hu.2⟩ a).continuousAt.continuousWithinAt)
      (fun u hu ↦ velocity_deriv ⟨hp.1.trans hu.1,hu.2.le⟩ a)
    rw [show velocity a 1 = 0 by simp [velocity],eq_div_iff (sub_pos.mpr hp.2).ne'] at he
    have hz0 := hp.1.trans hz.1
    have hh := mul_neg_of_neg_of_pos
      (mul_neg_of_pos_of_neg (rpow_pos_of_pos hz0 (a-1)) (log_neg hz0 hz.2)) (sub_pos.mpr hp.2)
    linarith
  rw [FKMLMixed.fast_velocity ha0 hp]
  have hx := hp.1
  apply (sub_le_self _ (by positivity : 0 ≤ p^a / a^2)).trans
  apply (add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg
    (mul_nonpos_of_nonneg_of_nonpos (by positivity) (log_nonpos hx.le hp.2.le)) ha0.le)).trans
  rw [div_le_iff₀ (by positivity)]
  nlinarith

private theorem left_distance (hq : q ∈ domain) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    (hp : p ∈ Ioo (0:ℝ) 1) :
    let D := physical q p - (q.1.1-q.1.2/q.2.1)
    0 < D ∧ p^(-q.2.1) ≤ 12*(1+D⁻¹) := by
  intro D
  have hx := hp.1
  have hy : 1-p ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_lt_self _ hx⟩
  have ha0 : 0 < q.2.1 := by linarith
  have he : D = q.1.2*(tail q.2.2 (1-p) + p^q.2.1/q.2.1) := by
    simp only [D,physical,show tail q.2.1 p = (1-p^q.2.1)/q.2.1 by simp [tail,ha0.ne']]
    ring
  obtain ⟨ht,ht'⟩ := tail_mvt q.2.2 hy hq.2.2.2
  have hD : 0 < D := he.symm ▸ mul_pos hq.1 (add_pos_of_nonneg_of_pos ht (by positivity))
  refine ⟨hD,?_⟩
  rcases le_total (1/2) p with h|h
  · have h' := rpow_le_rpow_of_exponent_ge hx hp.2.le
      (show (-1:ℝ) ≤ -q.2.1 by linarith [hq.2.1.2])
    rw [rpow_neg_one] at h'
    have hi := inv_anti₀ (by norm_num : (0:ℝ) < 1/2) h
    linarith [inv_pos.mpr hD]
  have hb := Strip.power_bound (p:=1-p) (by norm_num : (0:ℝ) < 1/2)
    ⟨by linarith,hy.2.le⟩ hq.2.2
  rw [sub_sub_cancel] at ht'
  have h₁ : tail q.2.2 (1-p) ≤ 4*p^q.2.1 := by
    have hpow := self_le_rpow_of_le_one hx.le hp.2.le hq.2.1.2
    linarith only [ht',mul_le_mul_of_nonneg_left hb hx.le,hpow]
  have h₂ : p^q.2.1/q.2.1 ≤ 2*p^q.2.1 := by
    rw [div_le_iff₀ ha0]
    linarith only [mul_le_mul_of_nonneg_left ha (rpow_pos_of_pos hx q.2.1).le]
  have hh : D ≤ 12*p^q.2.1 := by
    rw [he]
    apply (mul_le_mul hs (add_le_add h₁ h₂) (by positivity) (by norm_num)).trans_eq
    ring
  rw [rpow_neg hx.le,← one_div,div_le_iff₀ (by positivity)]
  have h' := mul_le_mul_of_nonneg_left hh (inv_pos.mpr hD).le
  rw [inv_mul_cancel₀ hD.ne'] at h'
  linarith only [h',rpow_pos_of_pos hx q.2.1]

theorem left_score_lower (hq : q ∈ domain) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    (hp : p ∈ Ioo (0:ℝ) 1) :
    let a := q.2.1
    let b := q.2.2
    let D := physical q p - (q.1.1-q.1.2/a)
    0 < D ∧ p^(a-1)*log p*displacement a b p - 100*(1-a)*(1+D⁻¹) ≤ leftScore a b p := by
  intro a b D
  obtain ⟨hD,hp'⟩ := left_distance hq hs ha hp
  have hd : 0 < D := hD
  have ha1 : a ≤ 1 := hq.2.1.2
  have hb1 : b ≤ 1 := hq.2.2.2
  have hv := left_velocity ha hp
  have hr : 0 ≤ contribution b a (1-p) := by
    have hx := sub_pos.mpr hp.2
    have hh := sub_nonneg.mpr hb1
    unfold contribution
    positivity
  have hl : contribution a b p ≤ (1-a)*p^(-a) := by
    rcases ha1.eq_or_lt with he|he
    · simp [he,contribution]
    exact (le_abs_self _).trans (contribution_bound he hp)
  have h := mul_le_mul (show velocity a p ≤ 4 from hv.2)
    (mul_le_mul_of_nonneg_left hp' (show 0 ≤ 1-a from sub_nonneg.mpr ha1))
    (mul_nonneg (sub_nonneg.mpr ha1) (rpow_pos_of_pos hp.1 _).le) (by norm_num)
  refine ⟨hD,?_⟩
  change velocity a p * ((1-a)*p^(-a)) ≤ 4*((1-a)*(12*(1+D⁻¹))) at h
  rw [leftScore,locationScore]
  linarith only [h,mul_nonneg hv.1 hr,mul_le_mul_of_nonneg_left hl hv.1,
    mul_nonneg (sub_nonneg.mpr ha1) (show 0 ≤ 1+D⁻¹ by positivity)]

end Asymptotics.FKMLContact
