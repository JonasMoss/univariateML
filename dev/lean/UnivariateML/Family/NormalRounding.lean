module

public import UnivariateML.Generic.ExactAccumulator
public import UnivariateML.Generic.Binary64
public import UnivariateML.Family.ClosedForm
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Normal MLE certificates from fixed-width moments

## Deviations
The general theorem takes grid coordinates, endpoints and ownership flags.
The binary64 theorem constructs these from finite words. Both require
successful integer comparisons. The C++ search and execution are separate.
-/

@[expose] public section

namespace UnivariateML.Normal

open UnivariateML.Generic.ExactAccumulator UnivariateML.Generic.Rounding

variable {n : ℕ}

private theorem scaled_sd (hn : 0 < n) (x : Fin n → ℝ) :
    sd x (mean x) ^ 2 * (n : ℝ) ^ 2 = n * (∑ i, x i ^ 2) - (∑ i, x i) ^ 2 := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hr : 0 ≤ residual x (mean x) := Finset.sum_nonneg fun i _ ↦ sq_nonneg _
  rw [sd, Real.sq_sqrt (div_nonneg hr hn'.le)]
  have he : residual x (mean x) =
      (∑ i, x i ^ 2) - 2 * (∑ i, x i) * mean x + n * (mean x) ^ 2 := by
    simp only [residual, sub_sq, Finset.sum_add_distrib, Finset.sum_sub_distrib,
      ← Finset.sum_mul, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul]
  rw [he, mean]
  field_simp
  ring

/-- The integer tests use the unrounded sum for both coefficients. -/
theorem joint_cells (hn : 0 < n) (hn64 : n < 2 ^ 64)
    {x : Fin n → ℝ} (hx : ∃ i j, x i ≠ x j)
    (z : Fin n → ℤ) (hz : ∀ i, (z i).natAbs < 2 ^ 2098)
    {h : ℝ} (hh : 0 < h) (grid : ∀ i, x i = (z i : ℝ) * (2 * h))
    {l u a b : ℤ} {ml mu sl su : Prop} (ha : 0 ≤ a) (hb : 0 ≤ b)
    (hm : accepts (2 * signed z) (l * n) (u * n) ml mu)
    (hs : accepts (4 * (n * squares z - signed z ^ 2))
      (a ^ 2 * (n : ℤ) ^ 2) (b ^ 2 * (n : ℤ) ^ 2) sl su) :
    ∃ p : ℝ × ℝ, (∀ q, q ∈ domain ∧
      IsMaxOn (fun r : ℝ × ℝ ↦ logLik x r.1 r.2) domain q ↔ q = p) ∧
      p.1 ∈ cell (l * h) (u * h) ml mu ∧ p.2 ∈ cell (a * h) (b * h) sl su := by
  obtain ⟨hS, hQ⟩ := moments hn64 z hz
  have sum : ∑ i, x i = (signed z : ℝ) * (2 * h) := by
    rw [hS, Int.cast_sum, Finset.sum_mul]
    exact Finset.sum_congr rfl fun i _ ↦ grid i
  have sqsum : ∑ i, x i ^ 2 = (squares z : ℝ) * (2 * h) ^ 2 := by
    rw [hQ, Int.cast_sum, Finset.sum_mul]
    exact Finset.sum_congr rfl fun i _ ↦ by rw [grid, mul_pow, Int.cast_pow]
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  refine ⟨(mean x, sd x (mean x)), jointMLE hn hx, ?_, ?_⟩
  · refine linear_cell hh (by positivity) ?_ hm
    push_cast
    rw [mean, div_mul_cancel₀ _ hn'.ne', sum]
    ring
  · refine square_cell hh (by positivity) ha hb (Real.sqrt_nonneg _) ?_ hs
    push_cast
    rw [scaled_sd hn, sum, sqsum]
    ring

open UnivariateML.Generic.Binary64

/-- Finite input and candidate words. The only numerical checks left to the
caller are integer comparisons. The sd candidate has a clear sign bit. -/
theorem joint_binary64 (hn : 0 < n) (hn64 : n < 2 ^ 64)
    (data : Fin n → ℕ) (hf : ∀ i, finite (data i))
    (hx : ∃ i j, decode (data i) ≠ decode (data j))
    {m s : ℕ} (fm : finite m) (fs : finite s) (sign : s < 2 ^ 63)
    (hm : accepts (2 * signed (coord ∘ data)) (left m * n) (right m * n)
      (mag m % 2 = 0) (ownsRight m))
    (hs : accepts (4 * (n * squares (coord ∘ data) - signed (coord ∘ data) ^ 2))
      (left s ^ 2 * (n : ℤ) ^ 2) (right s ^ 2 * (n : ℤ) ^ 2)
      (mag s % 2 = 0) (ownsRight s)) :
    ∃ p : ℝ × ℝ, (∀ q, q ∈ domain ∧
      IsMaxOn (fun r : ℝ × ℝ ↦ logLik (decode ∘ data) r.1 r.2) domain q ↔ q = p) ∧
      rounds p.1 m ∧ rounds p.2 s := by
  have hl : 0 ≤ left s := by rw [left, ite_eq_left sign]; positivity
  have hr : 0 ≤ right s := by rw [right, ite_eq_left sign]; positivity
  obtain ⟨p, hp, hmean, hsd⟩ := joint_cells hn hn64 (x := decode ∘ data) hx
    (coord ∘ data) (fun i ↦ coord_bound (hf i)) unit_pos (fun _ ↦ rfl) hl hr hm hs
  exact ⟨p, hp, signed_cell fm hmean, signed_cell fs hsd⟩

end UnivariateML.Normal
