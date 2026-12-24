module

public import Std

/-!
# FKML half-tie spacing test

Clear a common dyadic denominator from the sample distances and span.
The span uniform wins the strict comparison when its reciprocal likelihood
is smaller than the collapse reciprocal. Both reciprocals are homogeneous
of degree twice the length of the off-tie distance list.

## Deviations

This proves the arithmetic implication on natural-number distances. The
analytic collapse ceiling, extraction of distances and floating-point
outward rounding are separate obligations.
-/

public section
namespace UnivariateML.FKMLSpacing

def reciprocal (d : Nat) : List Nat → Nat
  | [] => 1
  | x :: xs => d * (x * x) * reciprocal d xs

theorem single {x w d : Nat} (hw : 0 < w)
    (h : (d = 2 ∧ 3*w ≤ 4*x) ∨ (d = 8 ∧ 3*w ≤ 8*x)) :
    w*w < d * (x*x) := by
  have hw2 := Nat.mul_pos hw hw
  rcases h with ⟨rfl, h⟩ | ⟨rfl, h⟩
  · have hh := Nat.mul_le_mul h h
    rw [Nat.mul_mul_mul_comm 3 w 3 w, Nat.mul_mul_mul_comm 4 x 4 x] at hh
    omega
  · have hh := Nat.mul_le_mul h h
    rw [Nat.mul_mul_mul_comm 3 w 3 w, Nat.mul_mul_mul_comm 8 x 8 x] at hh
    omega

theorem span_wins {w d : Nat} {xs : List Nat} (hw : 0 < w)
    (hne : xs ≠ []) (h : ∀ x ∈ xs, (d = 2 ∧ 3*w ≤ 4*x) ∨ (d = 8 ∧ 3*w ≤ 8*x)) :
    (w*w)^xs.length < reciprocal d xs := by
  induction xs with
  | nil => contradiction
  | cons x xs ih =>
    have hx := single hw (h x (by simp))
    have htail : (w*w)^xs.length ≤ reciprocal d xs := by
      by_cases he : xs = []
      · simp [he, reciprocal]
      · exact Nat.le_of_lt (ih he (fun y hy => h y (by simp [hy])))
    rw [List.length_cons, Nat.pow_succ, Nat.mul_comm, reciprocal]
    exact Nat.lt_of_lt_of_le (Nat.mul_lt_mul_of_pos_right hx
      (Nat.pow_pos (Nat.mul_pos hw hw))) (Nat.mul_le_mul_left _ htail)

end UnivariateML.FKMLSpacing
