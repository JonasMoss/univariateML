module

public import Asymptotics.Families.FKMLContactLeftProfile
import Mathlib.Tactic

set_option linter.style.header false

/-! # Weighted pieces of the moving FKML contact score, issue #142

The location score can have a pole at either endpoint. The factor
p^a controls the left pole, while log p suppresses the right pole.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Profile

variable {a t p : ℝ} (ha : a ∈ Icc (1/2:ℝ) 1) (ht : t ∈ Ico (1/2:ℝ) 1)
  (hp : p ∈ Ioo (0:ℝ) 1)

private theorem ratio {x y : ℝ} (hx : 1 ≤ x) (hy : 0 < y) :
    let r := x/(x+y)
    let u := 1/(1+y)
    0 ≤ r ∧ r ≤ 1 ∧ |r-u| ≤ 1-x⁻¹ := by
  have hx0 := zero_lt_one.trans_le hx
  have h : 1/(1+y) ≤ x/(x+y) := by
    rw [div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith
  have h' : x⁻¹ * (x/(x+y)) ≤ 1/(1+y) := by
    rw [← mul_div_assoc,inv_mul_cancel₀ hx0.ne']
    exact one_div_le_one_div_of_le (by positivity) (by linarith)
  have hr : x/(x+y) ≤ 1 := (div_le_one (by positivity)).mpr (by linarith)
  refine ⟨by positivity,hr,?_⟩
  rw [abs_of_nonneg (sub_nonneg.mpr h)]
  have hi := sub_nonneg.mpr (inv_le_one_of_one_le₀ hx)
  linarith only [h',mul_le_mul_of_nonneg_left hr hi]

include hp in
private theorem small : 1-(p^(a-1))⁻¹ ≤ (1-a)*|log p| := by
  have h := log_le_sub_one_of_pos (inv_pos.mpr (rpow_pos_of_pos hp.1 (a-1)))
  rw [log_inv,log_rpow hp.1] at h
  rw [abs_of_nonpos (log_nonpos hp.1.le hp.2.le)]
  linarith

include ha hp in
theorem displacement_bound (t : ℝ) :
    |p^(a-1)*displacement a t p| ≤ 1 ∧
    |p^(a-1)*displacement a t p - displacement 1 t p| ≤ (1-a)*|log p| := by
  have hx := one_le_rpow_of_pos_of_le_one_of_nonpos hp.1 hp.2.le (sub_nonpos.mpr ha.2)
  obtain ⟨hl,hr,hh⟩ := ratio hx (rpow_pos_of_pos (sub_pos.mpr hp.2) (t-1))
  simp only [displacement,sub_self,rpow_zero,mul_neg,← div_eq_mul_inv,abs_neg,neg_sub_neg]
  rw [abs_of_nonneg hl,abs_sub_comm,← one_div]
  exact ⟨hr,hh.trans (small (a:=a) hp)⟩

include ha ht hp in
private theorem log_weight :
    p^a*|log p| * |locationScore 1 t p| ≤ 4 := by
  have h₁ := hp.1
  have h₂ := sub_pos.mpr hp.2
  have ha0 : 0 < a := by linarith [ha.1]
  have hy : 1-p ∈ Ioo (0:ℝ) 1 := ⟨h₂,sub_lt_self _ h₁⟩
  have hh : |locationScore 1 t p| ≤ (1-p)⁻¹ := by
    rw [locationScore,show contribution 1 t p = 0 by simp [contribution],sub_zero]
    apply (contribution_bound ht.2 hy).trans
    apply (mul_le_of_le_one_left (rpow_pos_of_pos h₂ _).le (by linarith [ht.1])).trans
    rw [← rpow_neg_one]
    exact rpow_le_rpow_of_exponent_ge h₂ hy.2.le (by linarith [ht.2])
  apply (mul_le_mul_of_nonneg_left hh (by positivity : 0 ≤ p^a * |log p|)).trans
  rcases le_total p (1/2) with h|h
  · have h' := abs_log_mul_self_rpow_lt p a h₁ hp.2.le ha0
    rw [abs_mul,abs_of_pos (rpow_pos_of_pos h₁ _)] at h'
    have hu := one_div_le_one_div_of_le (by norm_num : (0:ℝ) < 1/2) ha.1
    have hv := inv_anti₀ (by norm_num : (0:ℝ) < 1/2) (by linarith : 1/2 ≤ 1-p)
    exact (mul_le_mul (by linarith : p^a * |log p| ≤ 2) (by linarith : (1-p)⁻¹ ≤ 2)
      (by positivity) (by norm_num)).trans (by norm_num)
  have hl := log_le_sub_one_of_pos (inv_pos.mpr h₁)
  rw [log_inv,← one_div,div_sub_one h₁.ne'] at hl
  rw [abs_of_nonpos (log_nonpos h₁.le hp.2.le),← div_eq_mul_inv,div_le_iff₀ h₂]
  apply (mul_le_of_le_one_left (neg_nonneg.mpr (log_nonpos h₁.le hp.2.le))
    (rpow_le_one h₁.le hp.2.le ha0.le)).trans
  exact hl.trans ((div_le_iff₀ h₁).mpr (by nlinarith))

include ha ht hp in
private theorem opposite_change :
    |contribution t a (1-p) - locationScore 1 t p| ≤
      2*(1-a)*|log p| * |locationScore 1 t p| := by
  let x := p^(a-1)
  let y := (1-p)^(t-1)
  let z := (1-t)*(1-p)^(t-2)
  have hx : 1 ≤ x := one_le_rpow_of_pos_of_le_one_of_nonpos hp.1 hp.2.le (sub_nonpos.mpr ha.2)
  have hx0 := zero_lt_one.trans_le hx
  have hy : 0 < y := rpow_pos_of_pos (sub_pos.mpr hp.2) _
  have hz : 0 ≤ z := mul_nonneg (sub_nonneg.mpr ht.2.le) (rpow_pos_of_pos (sub_pos.mpr hp.2) _).le
  have he : contribution t a (1-p) = z/(y+x)^2 := by simp [contribution,z,y,x]
  have hf : locationScore 1 t p = z/(y+1)^2 := by simp [locationScore,contribution,z,y]
  have hu : z/(y+x)^2 ≤ z/(y+1)^2 :=
    div_le_div_of_nonneg_left hz (by positivity) (pow_le_pow_left₀ (by positivity) (by linarith) 2)
  have hl : x⁻¹^2 * (z/(y+1)^2) ≤ z/(y+x)^2 := by
    rw [inv_pow,inv_mul_eq_div,← div_mul_eq_div_div]
    apply div_le_div_of_nonneg_left hz (by positivity)
    rw [← mul_pow]
    exact pow_le_pow_left₀ (by positivity) (by nlinarith) 2
  rw [he,hf,abs_of_nonpos (sub_nonpos.mpr hu),abs_of_nonneg (by positivity : 0 ≤ z/(y+1)^2)]
  have h : 1-x⁻¹^2 ≤ 2*(1-a)*|log p| := by
    have hb : 1-x⁻¹ ≤ (1-a)*|log p| := small (a:=a) hp
    nlinarith [sq_nonneg (1-x⁻¹)]
  linarith only [hl,mul_le_mul_of_nonneg_right h (by positivity : 0 ≤ z/(y+1)^2)]

include ha ht hp in
theorem location_change :
    p^a * |locationScore a t p - locationScore 1 t p| ≤ 9*(1-a) ∧
    |p^a * locationScore a t p - p * locationScore 1 t p| ≤ 13*(1-a) ∧
    p*|log p| * |locationScore 1 t p| ≤ 4 := by
  have hx := rpow_pos_of_pos hp.1 a
  have hh := sub_nonneg.mpr ha.2
  have hw := log_weight ha ht hp
  have hle := self_le_rpow_of_le_one hp.1.le hp.2.le ha.2
  have h₁ : p^a * |contribution a t p| ≤ 1-a := by
    rcases ha.2.eq_or_lt with he|he
    · simp [he,contribution]
    apply (mul_le_mul_of_nonneg_left (contribution_bound he hp) hx.le).trans_eq
    rw [rpow_neg hp.1.le]
    field_simp
  have h₂ : p^a * |locationScore a t p - locationScore 1 t p| ≤ 9*(1-a) := by
    rw [locationScore,sub_right_comm]
    apply (mul_le_mul_of_nonneg_left ((abs_sub _ _).trans
      (add_le_add (opposite_change ha ht hp) le_rfl)) hx.le).trans
    linarith only [h₁,mul_le_mul_of_nonneg_left hw hh]
  refine ⟨h₂,?_,(mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hle (abs_nonneg _))
    (abs_nonneg _)).trans hw⟩
  have h₃ : p^a-p ≤ p^a*((1-a)*|log p|) := by
    have h := mul_le_mul_of_nonneg_left (small (a:=a) hp) hx.le
    rw [mul_sub,mul_one,← div_eq_mul_inv,← rpow_sub hp.1,show a-(a-1) = 1 by ring,rpow_one] at h
    exact h
  rw [show p^a * locationScore a t p - p * locationScore 1 t p =
    p^a*(locationScore a t p - locationScore 1 t p) + (p^a-p)*locationScore 1 t p by ring]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_mul,abs_of_pos hx,abs_of_nonneg (sub_nonneg.mpr hle)]
  linarith only [h₂,mul_le_mul_of_nonneg_left hw hh,
    mul_le_mul_of_nonneg_right h₃ (abs_nonneg (locationScore 1 t p))]

end Asymptotics.FKMLContact.Profile
