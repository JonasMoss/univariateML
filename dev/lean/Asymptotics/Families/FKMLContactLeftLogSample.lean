module

public import Asymptotics.Families.FKMLContactLeftUpper
public import Asymptotics.Families.FKMLFractionalTail
import Mathlib.Tactic

set_option linter.style.header false

/-! # Controlling a fitted FKML log probability by the original observation

Issue #142. The clearance floor ensures that the inverse sample size
is bounded by the square root of the fitted clearance.
-/

public section
noncomputable section
open Real Set
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t R p v : ℝ} {q : Chart} {n : ℕ}

private theorem clearance_floor {D : ℝ} (hR : 0 < R) (hn : 1 ≤ n)
    (hp : p ∈ Ioo (0:ℝ) 1) (he : p ≤ D + R/(n:ℝ)) (hd : (n:ℝ)^(-(9:ℝ)/8) ≤ D) :
    (p/(1+R))^2 ≤ D := by
  have hn' : (1:ℝ) ≤ n := by exact_mod_cast hn
  have hn0 := zero_lt_one.trans_le hn'
  have hD := (rpow_pos_of_pos hn0 _).trans_le hd
  have hx := hp.1
  have h₁ : (n:ℝ)⁻¹ ≤ √D := by
    apply Real.le_sqrt_of_sq_le
    rw [inv_pow,← rpow_two,← rpow_neg hn0.le]
    exact (rpow_le_rpow_of_exponent_le hn' (by norm_num : -(2:ℝ) ≤ -9/8)).trans hd
  have h₂ : p/(1+R) ≤ √D := by
    rw [div_le_iff₀ (by positivity)]
    rcases le_total 1 (√D) with h|h
    · exact hp.2.le.trans (one_le_mul_of_one_le_of_one_le h (by linarith))
    rw [div_eq_mul_inv] at he
    nlinarith only [he,mul_le_mul_of_nonneg_left h₁ hR.le,
      mul_le_mul_of_nonneg_left h (sqrt_nonneg D),sq_sqrt hD.le]
  exact (pow_le_pow_left₀ (by positivity) h₂ 2).trans_eq (sq_sqrt hD.le)

theorem left_log_sample (ht : t ∈ Ico (1/2:ℝ) 1) (hR : 0 < R) (hn : 1 ≤ n)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : v ∈ Ioo (0:ℝ) 1)
    (hq : q ∈ domain) (hs : q.1.2 ≤ 2) (ha : 1/2 ≤ q.2.1)
    (he : physical q v = gap 1 t p) (hb : |q.1.1-q.1.2/q.2.1| ≤ R/(n:ℝ))
    (hd : (n:ℝ)^(-(9:ℝ)/8) ≤ gap 1 t p-(q.1.1-q.1.2/q.2.1)) :
    |log v| ≤ 200*(1+R)*(1+|log p|) := by
  have hx := hp.1
  have hg := power_le_gap one_pos (show t ∈ Icc (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2.le⟩)
    ⟨hp.1.le,hp.2⟩
  rw [rpow_one] at hg
  have h := clearance_floor hR hn hp (by linarith only [hg,(abs_le.mp hb).2]) hd
  rw [← he] at h
  apply (left_log_clearance hq hs ha hv (by positivity) h).trans
  rw [log_pow,log_div hx.ne' (by positivity),abs_mul]
  norm_num
  have hl := abs_sub (log p) (log (1+R))
  rw [abs_of_nonneg (log_nonneg (by linarith : 1 ≤ 1+R))] at hl
  linarith only [hl,log_le_sub_one_of_pos (by positivity : 0 < 1+R),hR,abs_nonneg (log p),
    mul_nonneg hR.le (abs_nonneg (log p))]

end Asymptotics.FKMLContact
