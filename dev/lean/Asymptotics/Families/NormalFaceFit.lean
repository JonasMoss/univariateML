module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Algebra.BigOperators.Field
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# The exact normal loss for a convolution fit

The fitted normal is the comparison point for the shape expansion. The
quadratic cost below uses only the trial scale bound. It holds with the
mean fitted freely or held at zero.

## Deviations

Use standardized observations and omit the data-independent constant
from the average log likelihood. The sample variance must be positive.
-/

@[expose] public section

open Real

namespace Asymptotics.NormalFaceFit

variable {n : ℕ} {x : Fin n → ℝ} {m s a v r : ℝ}

noncomputable def first (x : Fin n → ℝ) := (∑ i, x i) / (n : ℝ)
noncomputable def second (x : Fin n → ℝ) := (∑ i, x i ^ 2) / (n : ℝ)
noncomputable def scale (x : Fin n → ℝ) (a : ℝ) := √(second x - a^2)
noncomputable def normal (x : Fin n → ℝ) (m s : ℝ) :=
  -log s - (second x - 2 * m * first x + m^2) / (2 * s^2)

/-- The formula is the sample likelihood, up to a common additive constant. -/
theorem average (hn : 0 < n) (x : Fin n → ℝ) (m s K : ℝ) :
    (∑ i, (K - ((x i - m) / s)^2 / 2 - log s)) / (n : ℝ) = K + normal x m s := by
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul, div_pow, ← Finset.sum_div, sub_sq, ← Finset.mul_sum, ← Finset.sum_mul,
    Finset.sum_add_distrib]
  unfold normal second first
  have hn' : (n : ℝ) ≠ 0 := by positivity
  simp only [div_eq_mul_inv]
  field_simp
  ring

theorem fitted (h₁ : |first x| ≤ r) (h₂ : |second x - 1| ≤ r)
    (ha : a = first x ∨ a = 0) (hr : r ≤ 1 / 4) :
    0 < scale x a ∧ (scale x a)^2 = second x - a^2 ∧
      |a| ≤ r ∧ |scale x a - 1| ≤ 2 * r := by
  have hr0 := (abs_nonneg _).trans h₁
  have ha' : |a| ≤ r := by rcases ha with rfl | rfl <;> simp [h₁, hr0]
  have hsq := pow_le_pow_left₀ (abs_nonneg _) ha' 2
  rw [sq_abs] at hsq
  obtain ⟨hl, hu⟩ := abs_le.mp h₂
  have hpos : 0 < second x - a^2 := by nlinarith
  have h : 0 < scale x a := sqrt_pos.mpr hpos
  have he : (scale x a)^2 = second x - a^2 := sq_sqrt hpos.le
  refine ⟨h, he, ha', abs_le.mpr ⟨?_, ?_⟩⟩
  · nlinarith [mul_nonneg hr0 h.le]
  · nlinarith [sq_nonneg a, sq_nonneg (scale x a - 1)]

/-- For a held mean we require both means to equal zero. -/
theorem loss (ha : a = first x ∨ (a = 0 ∧ m = 0)) (hv : 0 < v)
    (he : v ^ 2 = second x - a ^ 2) (hs : 0 < s) :
    normal x m s - normal x a v ≤ -((m - a)^2 + (s - v)^2) / (2 * s^2) := by
  have h₀ : second x - 2 * a * first x + a^2 = v^2 := by
    rcases ha with h | h
    · rw [h] at he ⊢
      nlinarith
    · rw [h.1] at he ⊢
      nlinarith
  have h₁ : second x - 2 * m * first x + m^2 = v^2 + (m - a)^2 := by
    rcases ha with h | h
    · rw [h] at he ⊢
      nlinarith
    · rw [h.1,h.2]
      rw [h.1] at he
      nlinarith
  have ht := Real.log_le_sub_one_of_pos (div_pos hv hs)
  rw [log_div hv.ne' hs.ne'] at ht
  unfold normal
  rw [h₀,h₁]
  field_simp at ht ⊢
  nlinarith only [mul_le_mul_of_nonneg_right ht hs.le]

theorem cost (ha : a = first x ∨ (a = 0 ∧ m = 0)) (hv : 0 < v)
    (he : v ^ 2 = second x - a ^ 2) (hs : 0 < s) (hS : s ≤ 2) :
    normal x m s - normal x a v ≤ -(1 / 16) * (|m - a| + |s - v|)^2 := by
  apply (loss ha hv he hs).trans
  rw [div_le_iff₀ (by positivity : 0 < 2 * s^2)]
  have hsq : s^2 ≤ 4 := by nlinarith
  nlinarith only [mul_le_mul_of_nonneg_right hsq (sq_nonneg (|m - a| + |s - v|)),
    sq_nonneg (|m - a| - |s - v|), sq_abs (m - a), sq_abs (s - v)]

end Asymptotics.NormalFaceFit
