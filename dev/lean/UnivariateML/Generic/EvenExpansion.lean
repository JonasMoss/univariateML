module

public import UnivariateML.Generic.FlatExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Factorial remainders from positive even truncation orders

For the digamma expansion the constant and linear terms are special.
Starting from degree two only even powers occur. On the unit disc the
next even bound suffices for each odd truncation order above one.
-/

@[expose] public section

namespace UnivariateML.FlatExpansion
open Real
open scoped Nat

noncomputable section

/-- Constants which also cover zeroth and first order truncation. -/
def evenConstant (c : ℕ → ℂ) (C A : ℝ) : ℝ :=
  C * A ^ 2 * 2 + ‖c 1‖ + ‖c 0‖ + C * A

private lemma step {z v : ℂ} (c : ℕ → ℂ) (k : ℕ) :
    ‖v - ∑ j ∈ Finset.range k, c j * z ^ j‖ ≤
      ‖v - ∑ j ∈ Finset.range (k + 1), c j * z ^ j‖ + ‖c k‖ * ‖z‖ ^ k := by
  rw [Finset.sum_range_succ, ← norm_pow, ← norm_mul, sub_add_eq_sub_sub]
  exact le_trans (le_of_eq (congrArg norm (sub_add_cancel _ _).symm)) (norm_add_le _ _)

/-- Fill the missing orders with a single geometric enlargement. -/
theorem even_orders {z v : ℂ} {c : ℕ → ℂ} {C A : ℝ}
    (hz : ‖z‖ ≤ 1) (hC : 0 ≤ C) (hA : 1 ≤ A)
    (ho : ∀ j : ℕ, 1 ≤ j → c (2 * j + 1) = 0)
    (he : ∀ n : ℕ, 1 ≤ n →
      ‖v - ∑ j ∈ Finset.range (2 * n), c j * z ^ j‖ ≤
        C * A ^ (2 * n) * (2 * n)! * ‖z‖ ^ (2 * n)) (k : ℕ) :
    ‖v - ∑ j ∈ Finset.range k, c j * z ^ j‖ ≤
      evenConstant c C A * (2 * A) ^ k * k ! * ‖z‖ ^ k := by
  have hA₀ : 0 < A := by linarith
  have hCA : C * A ≤ evenConstant c C A := by
    unfold evenConstant
    exact le_add_of_nonneg_left (by positivity)
  have hC' := (le_mul_of_one_le_right hC hA).trans hCA
  have h₁ : ‖v - ∑ j ∈ Finset.range 1, c j * z ^ j‖ ≤
      (C * A ^ 2 * 2 + ‖c 1‖) * ‖z‖ := by
    refine (step c 1).trans ?_
    rw [add_mul, pow_one]
    refine add_le_add ?_ le_rfl
    have h := he 1 le_rfl
    norm_num at h
    exact h.trans (mul_le_mul_of_nonneg_left (pow_le_of_le_one (norm_nonneg z) hz
      (by decide : 2 ≠ 0)) (by positivity))
  by_cases hk : k = 0
  · subst k
    refine (step c 0).trans ?_
    simp only [pow_zero, Nat.factorial_zero, Nat.cast_one, mul_one, evenConstant]
    have h := h₁.trans (mul_le_of_le_one_right (by positivity) hz)
    linarith [mul_nonneg hC hA₀.le]
  by_cases hk' : k = 1
  · subst k
    simp only [pow_one, Nat.factorial_one, Nat.cast_one, mul_one]
    apply h₁.trans
    apply mul_le_mul_of_nonneg_right _ (norm_nonneg _)
    apply le_trans _ (le_mul_of_one_le_right (hC.trans hC') (by linarith : 1 ≤ 2 * A))
    unfold evenConstant
    linarith [norm_nonneg (c 0), mul_nonneg hC hA₀.le]
  rcases Nat.even_or_odd k with ⟨n, hn⟩ | ⟨n, hn⟩
  · rw [← two_mul] at hn
    subst k
    refine (he n (by omega)).trans ?_
    have : 0 ≤ evenConstant c C A := hC.trans hC'
    gcongr
    linarith
  · subst k
    let k := 2 * n + 1
    have h := he (n + 1) (by omega)
    rw [show 2 * (n + 1) = k + 1 by unfold k; omega, Finset.sum_range_succ,
      show c k = 0 from ho n (by omega), zero_mul, add_zero] at h
    refine h.trans ?_
    have hk₂ : (k : ℝ) + 1 ≤ 2 ^ k := by
      exact_mod_cast (Nat.lt_two_pow_self (n := k))
    rw [pow_succ, Nat.factorial_succ, Nat.cast_mul, Nat.cast_add, Nat.cast_one,
      pow_succ ‖z‖, mul_pow]
    calc
      _ = (C * A) * ((k : ℝ) + 1) * A ^ k * k ! * (‖z‖ ^ k * ‖z‖) := by ring
      _ ≤ evenConstant c C A * 2 ^ k * A ^ k * k ! * (‖z‖ ^ k * 1) := by
        have : 0 ≤ evenConstant c C A := hC.trans hC'
        gcongr
      _ = _ := by unfold k; ring

end
end UnivariateML.FlatExpansion
