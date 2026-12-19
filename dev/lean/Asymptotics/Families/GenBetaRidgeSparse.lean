module

public import Asymptotics.Families.GenBetaRidgeBasic
import Asymptotics.Families.GenBetaSoftProfile

set_option linter.style.header false

/-! # The sparse end of the exponential ridge

An upper Gamma ratio bound gives a logarithmic majorant in the upper
shape. Optimizing this majorant controls every upper shape at once. A
single observation, in particular a sample minimum, suffices for the
lower bound on the sum of negative kernels.

## Deviations

These bounds are deterministic. They apply when the lower shape is at
most one. The moderate count bound assumes a lower bound on the observed
sum. The rate-only likelihood gain must be controlled separately.
-/

public section
open Real
namespace Asymptotics.GenBetaRidge

variable {n : ℕ} {x : Fin n → ℝ} {a l p q R c : ℝ}

theorem gain_shape_eq (x : Fin n → ℝ) (a l q : ℝ) :
    gain x a l q - gain x a l 1 =
      n * partition (l / a) q + (q - 1) * ∑ i, kernel (a * x i) := by
  have hz : partition (l / a) 1 = 0 := by simp [partition]
  rw [gain, gain, ← Finset.sum_sub_distrib, Finset.mul_sum]
  conv_rhs =>
    lhs
    rw [← nsmul_eq_mul, ← Fintype.card_fin n, ← Finset.card_univ, ← Finset.sum_const]
  rw [← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro i _
  unfold point
  rw [hz]
  ring

private theorem partition_upper (hp : 0 < p) (hp' : p ≤ 1) (hq : 0 < q) :
    partition p q ≤ p * (1 + log q) := by
  have hu := (GenBetaSoft.error_bounds hp hp' hq).2
  have hl := (GenBetaSoft.error_bounds hp hp' one_pos).1
  simp only [GenBetaSoft.error, div_one, Gamma_one, log_one, mul_zero, sub_zero] at hu hl
  unfold partition
  linarith

theorem kernel_sum_lower (hx : ∀ j, 0 < x j) (ha : 0 < a) (j : Fin n) :
    exp (-(a * x j)) ≤ -(∑ i, kernel (a * x i)) := by
  have h (i : Fin n) : exp (-(a * x i)) ≤ -kernel (a * x i) := by
    have h₁ : exp (-(a * x i)) < 1 := exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha (hx i)))
    unfold kernel
    linarith [log_le_sub_one_of_pos (sub_pos.mpr h₁)]
  rw [← Finset.sum_neg_distrib]
  exact (h j).trans (Finset.single_le_sum (fun i _ ↦ (exp_pos _).le.trans (h i))
    (Finset.mem_univ j))

private theorem optimize_shape {s T : ℝ} (hs : 0 < s) (hT : 0 < T) (hq : 0 < q) :
    s * (1 + log q) - (q - 1) * T ≤ T + s * log (s / T) := by
  have h := log_le_sub_one_of_pos (div_pos (mul_pos hq hT) hs)
  rw [log_div (mul_pos hq hT).ne' hs.ne', log_mul hq.ne' hT.ne'] at h
  have h' := mul_le_mul_of_nonneg_left h hs.le
  rw [mul_sub, mul_sub, mul_div_cancel₀ _ hs.ne', mul_one] at h'
  rw [log_div hs.ne' hT.ne']
  linarith

/-- Uniform in the upper shape, with the exact maximizer of the logarithmic bound. -/
theorem shape_gain_upper (hn : 0 < n) (ha : 0 < a) (hl : 0 < l) (hp' : l / a ≤ 1)
    (hq : 0 < q) (hT : 0 < -(∑ i, kernel (a * x i))) :
    gain x a l q - gain x a l 1 ≤ -(∑ i, kernel (a * x i)) +
      n * (l / a) * log (n * (l / a) / -(∑ i, kernel (a * x i))) := by
  rw [gain_shape_eq]
  refine le_trans ?_ (optimize_shape (s := n * (l / a)) (by positivity) hT hq)
  rw [mul_neg, sub_neg_eq_add, mul_assoc]
  exact add_le_add_left (mul_le_mul_of_nonneg_left
    (partition_upper (div_pos hl ha) hp' hq) (Nat.cast_nonneg _)) _

private theorem count_upper (n : ℕ) (ha : 0 < a) (hl' : l ≤ 2) :
    n * (l / a) ≤ 2 * (n / a) := by
  rw [← mul_div_assoc, ← mul_div_assoc, mul_comm (n : ℝ)]
  exact div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right hl' (Nat.cast_nonneg _)) ha.le

/-- Any observation works as a witness. Choosing the minimum gives the sharpest bound. -/
theorem sparse_gain (hx : ∀ j, 0 < x j) (ha : 0 < a) (hl : 0 < l) (hl' : l ≤ 2)
    (hp' : l / a ≤ 1) (hq : 0 < q) (hR : 1 ≤ R) (hr : n / a ≤ R) (j : Fin n) :
    gain x a l q - gain x a l 1 ≤
      -(∑ i, kernel (a * x i)) + 2 * R * (1 + log R) + 2 * n * x j := by
  have hn : 0 < n := Nat.zero_lt_of_lt j.isLt
  have hT := kernel_sum_lower hx ha j
  have hT' := (exp_pos _).trans_le hT
  have hs : 0 < n * (l / a) := by positivity
  have hu := (count_upper n ha hl').trans (mul_le_mul_of_nonneg_left hr (by norm_num))
  have hw : log (n * (l / a) / -(∑ i, kernel (a * x i))) ≤ 1 + log R + a * x j := by
    have hr' := one_pos.trans_le hR
    have hb := log_le_log hs hu
    rw [log_mul (by norm_num) hr'.ne'] at hb
    have hb' := log_le_log (exp_pos _) hT
    rw [log_exp] at hb'
    rw [log_div hs.ne' hT'.ne']
    linarith [log_le_sub_one_of_pos (show (0 : ℝ) < 2 by norm_num)]
  refine (shape_gain_upper hn ha hl hp' hq hT').trans ?_
  rw [add_assoc]
  apply add_le_add_right
  refine (mul_le_mul_of_nonneg_left hw hs.le).trans ?_
  rw [mul_add]
  refine add_le_add (mul_le_mul_of_nonneg_right hu (add_nonneg zero_le_one (log_nonneg hR))) ?_
  have h := mul_le_mul_of_nonneg_right (count_upper n ha hl') (mul_pos ha (hx j)).le
  apply h.trans
  field_simp
  exact le_rfl

/-- Linear in the effective count when the observed sum is bounded above and below
by constant multiples of that count. Only the lower bound is needed as input here. -/
theorem moderate_gain (hn : 0 < n) (ha : 0 < a) (hl : 0 < l) (hl' : l ≤ 2)
    (hp' : l / a ≤ 1) (hq : 0 < q) (hc : 0 < c)
    (hT : c * (n / a) ≤ -(∑ i, kernel (a * x i))) :
    gain x a l q - gain x a l 1 ≤
      -(∑ i, kernel (a * x i)) + 2 * (n / a) * max (log (2 / c)) 0 := by
  have hT' : 0 < -(∑ i, kernel (a * x i)) := lt_of_lt_of_le (by positivity) hT
  have hu := count_upper n ha hl'
  have hdiv : n * (l / a) / -(∑ i, kernel (a * x i)) ≤ 2 / c := by
    rw [div_le_div_iff₀ hT' hc]
    have h := mul_le_mul_of_nonneg_right hu hc.le
    linarith
  refine (shape_gain_upper hn ha hl hp' hq hT').trans ?_
  exact add_le_add_right (mul_le_mul_of_nonneg_left
    ((log_le_log (by positivity) hdiv).trans (le_max_left _ _)) (by positivity)
    |>.trans (mul_le_mul_of_nonneg_right hu (le_max_right _ _))) _

#print axioms sparse_gain
#print axioms moderate_gain

end Asymptotics.GenBetaRidge
end
