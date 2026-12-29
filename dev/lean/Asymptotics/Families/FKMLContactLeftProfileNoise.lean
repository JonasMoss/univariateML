module

public import Asymptotics.Families.FKMLContactLeftProfileBound
import Mathlib.Tactic

set_option linter.style.header false

/-! # Error in the nuisance term of the FKML profile score, issue #142 -/

@[expose] public section
noncomputable section
open Real Set
namespace Asymptotics.FKMLContact

def nuisance (L : Bool) (t p : ℝ) := if L then -J t p/t else J t p

variable {a t v p d b g A : ℝ}

private theorem split_noise (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1)
    (hv : v ∈ Ioo (0:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1) (p : ℝ) :
    |profiled L t a v - anchoredScore t v/(1+t) - nuisance L t p| ≤
      100*(1-a)*(1+|log v|^2) + 2*|J t v-J t p| := by
  have ht0 : 0 < t := by linarith [ht.1]
  have he : profiled L t 1 v = anchoredScore t v/(1+t) + nuisance L t v := by
    cases L
    · exact profiled_false_one ht0 v
    simpa [nuisance,sub_eq_add_neg,neg_div] using profiled_true_one ht0 v
  rw [show profiled L t a v - anchoredScore t v/(1+t) - nuisance L t p =
    (profiled L t a v - profiled L t 1 v) + (nuisance L t v - nuisance L t p) by rw [he]; ring]
  apply (abs_add_le _ _).trans
  apply add_le_add (left_profile_bound_log ha ht hv L)
  cases L
  · exact le_mul_of_one_le_left (abs_nonneg _) (by norm_num)
  simp only [nuisance,↓reduceIte,← sub_div,neg_sub_neg,abs_div,abs_of_pos ht0]
  rw [abs_sub_comm,div_le_iff₀ ht0]
  linarith only [mul_le_mul_of_nonneg_left ht.1 (abs_nonneg (J t v-J t p))]

private theorem collect {X B : ℝ} (hB : 1 ≤ B) (hp : 0 < p) (hg : 0 < g)
    (hd : 0 ≤ d) (hb : 0 ≤ b)
    (h : X ≤ 100*(4*d)*(1+B^2)+2*(48000*(2*B)*(9*(5*d*(2*B)+b/p*(3*B))+21*d/g))) :
    X ≤ 10^9*B^2*(d + d/g + b/p) := by
  have hB₀ : 0 ≤ B := by linarith
  have hu : B ≤ B^2 := by nlinarith
  have hd' := div_nonneg hd hg.le
  have hb' := div_nonneg hb hp.le
  rw [mul_div_assoc] at h
  linarith only [h,mul_nonneg (sq_nonneg B) hd,mul_nonneg (sq_nonneg B) hd',
    mul_nonneg (sq_nonneg B) hb',mul_le_mul_of_nonneg_right hu hd',
    mul_le_mul_of_nonneg_right (hB.trans hu) hd]

theorem profile_noise (L : Bool) (ht : t ∈ Ico (1/2:ℝ) 1)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1) (ha : a ∈ Icc (1/2:ℝ) 1)
    (had : 1-a ≤ 4*d) (hd : 0 ≤ d) (hb : 0 ≤ b) (hg : 0 < g)
    (hA : |log v| ≤ A*(1+|log p|+|log (1-p)|)) (hA₁ : 1 ≤ A)
    (hJ : |J t v-J t p| ≤ 48000*(1+|log p|+|log (1-p)|+|log v|)*(|log v-log p|+21*d/g))
    (hl : |log v-log p| ≤ 9*(5*d*(1+|log v|)+b/p*(1+|log v|+|log p|))) :
    |profiled L t a v - anchoredScore t v/(1+t) - nuisance L t p| ≤
      10^9*A^2*((1+|log p|+|log (1-p)|)^2*(1+g⁻¹)*d + (1+|log p|+|log (1-p)|)^2/p*b) := by
  let M := 1+|log p|+|log (1-p)|
  let B := A*M
  have hM : 1+|log p| ≤ M := le_add_of_nonneg_right (abs_nonneg _)
  have hM₁ : 1 ≤ M := (le_add_of_nonneg_right (abs_nonneg _)).trans hM
  have hMB : M ≤ B := le_mul_of_one_le_left (by linarith) hA₁
  have hB := hM₁.trans hMB
  have hB₀ : 0 ≤ B := by linarith
  have hx := hp.1
  have hv' : |log v| ≤ B := hA
  have h₁ : |log v-log p| ≤ 9*(5*d*(2*B)+b/p*(3*B)) := by
    apply hl.trans
    exact mul_le_mul_of_nonneg_left (add_le_add
      (mul_le_mul_of_nonneg_left (by linarith) (by positivity))
      (mul_le_mul_of_nonneg_left (by linarith) (by positivity))) (by norm_num)
  have h₂ : |J t v-J t p| ≤ 48000*(2*B)*(9*(5*d*(2*B)+b/p*(3*B))+21*d/g) := by
    apply hJ.trans
    exact mul_le_mul (mul_le_mul_of_nonneg_left (show M+|log v| ≤ 2*B by linarith)
      (by norm_num)) (add_le_add h₁ le_rfl) (by positivity) (by positivity)
  apply (split_noise L ht hv ha p).trans
  refine le_trans (collect hB hx hg hd hb ?_) ?_
  · exact add_le_add (mul_le_mul (mul_le_mul_of_nonneg_left had (by norm_num))
      (add_le_add le_rfl (pow_le_pow_left₀ (abs_nonneg _) hv' 2)) (by positivity) (by positivity))
      (mul_le_mul_of_nonneg_left h₂ (by norm_num))
  · unfold B M
    exact le_of_eq (by ring)

end Asymptotics.FKMLContact
