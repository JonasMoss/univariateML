module

public import Std

/-!
# Joint sample extremes in the FKML family

The survival function calculation and contact correction in
`dev/research/fkml/theory.md`. For a sample of size n, let p be its
smallest uniform quantile, or one minus its largest uniform quantile.
The joint survival at x, y of the two scaled gaps n p is the scalar
survival polynomial evaluated at x + y once n ≥ x + y.

## Deviations

This module proves deterministic statements over a linearly ordered
field. It assumes the two scalar survival limits and an Archimedean
bound in the limit transfer. The interpretation in terms of iid sampling,
the exponential formula for the scalar limits, and weak convergence are
outside this module. For the FKML correction we assume the opposite-tail
quantile envelope. Analytically this follows by integrating u^(r−1)
between 1−p and 1, using 1 ≤ u^(r−1) ≤ u^(-2) for −1 ≤ r ≤ 1.
-/

@[expose] public section

namespace UnivariateML.FKML.Extremes

open Lean.Grind
attribute [local instance] Semiring.natCast

variable {R : Type} [Field R] [LE R] [LT R] [Std.IsLinearOrder R]
    [OrderedRing R] [Std.LawfulOrderLT R]

private theorem pow_unit {p : R} (hp : 0 ≤ p) (hu : p ≤ 1) (n : Nat) :
    0 ≤ p^n ∧ p^n ≤ 1 := by
  induction n with
  | zero => rw [Semiring.pow_zero]; grind
  | succ n ih =>
    rw [Semiring.pow_succ]
    have := OrderedRing.mul_nonneg ih.1 hp
    have := OrderedRing.mul_le_mul_of_nonneg_right ih.2 hp
    grind

private theorem pow_gap {p q : R} (hp : 0 ≤ p) (hpq : p ≤ q) (hq : q ≤ 1) (n : Nat) :
    0 ≤ q^n - p^n ∧ q^n - p^n ≤ (n : R) * (q - p) := by
  induction n with
  | zero => rw [Semiring.pow_zero, Semiring.pow_zero]; grind
  | succ n ih =>
    rw [Semiring.pow_succ, Semiring.pow_succ, Semiring.natCast_succ]
    have hu := pow_unit hp (by grind) n
    have h1 := OrderedRing.mul_nonneg ih.1 (show 0 ≤ q by grind)
    have h2 := OrderedRing.mul_nonneg hu.1 (show 0 ≤ q - p by grind)
    have h3 := OrderedRing.mul_le_mul_of_nonneg_left hq ih.1
    have h4 := OrderedRing.mul_le_mul_of_nonneg_right hu.2 (show 0 ≤ q - p by grind)
    grind

omit [LE R] [LT R] [Std.IsLinearOrder R] [OrderedRing R] [Std.LawfulOrderLT R] in
private theorem mul_pow (x y : R) (n : Nat) : (x * y)^n = x^n * y^n := by
  induction n with
  | zero => simp only [Semiring.pow_zero, Semiring.one_mul]
  | succ n ih => simp only [Semiring.pow_succ, ih]; grind

private theorem unmul {x y z : R} (h : x * z ≤ y * z) (hz : 0 < z) : x ≤ y := by
  by_cases ht : y < x
  · have := OrderedRing.mul_lt_mul_of_pos_right ht hz
    grind
  · grind

private theorem div_nonneg {x y : R} (hx : 0 ≤ x) (hy : 0 < y) : 0 ≤ x / y := by
  apply unmul (z := y) _ hy
  rw [Semiring.zero_mul, Field.div_mul_cancel (by grind)]
  exact hx

/-- For 0 ≤ x ≤ n this polynomial gives the survival of either scaled gap.
Its early terms when n < x do not enter the limiting statement. -/
def survival (n : Nat) (x : R) : R := (1 - x / (n : R)) ^ n

/-- The joint survival differs from the product by at most xy / n.
The sign encodes negative dependence at finite n. -/
theorem survival_gap {x y : R} {n : Nat} (hn : 0 < (n : R))
    (hx : 0 ≤ x) (hy : 0 ≤ y) (hxy : x + y ≤ (n : R)) :
    0 ≤ survival n x * survival n y - survival n (x + y) ∧
    survival n x * survival n y - survival n (x + y) ≤ x * y / (n : R) := by
  let N := (n : R)
  have hn' : N ≠ 0 := by unfold N; grind
  have h₁ := Field.div_mul_cancel (x := x) hn'
  have h₂ := Field.div_mul_cancel (x := y) hn'
  have h₃ := Field.div_mul_cancel (x := x + y) hn'
  have h₄ := Field.div_mul_cancel (x := x * y) hn'
  have hsum : (x + y) / N = x / N + y / N := by
    rw [Field.div_eq_mul_inv, Semiring.right_distrib]
    simp only [Field.div_eq_mul_inv]
  have hxy' : (x + y) / N ≤ 1 := by
    apply unmul (z := N) _ hn
    rw [h₃, Semiring.one_mul]
    exact hxy
  have hx' := div_nonneg hx hn
  have hy' := div_nonneg hy hn
  have hprod := OrderedRing.mul_nonneg hx' hy'
  have hu := OrderedRing.mul_le_mul_of_nonneg_right (show 1 - x / N ≤ 1 by grind)
    (show 0 ≤ 1 - y / N by grind)
  have h := pow_gap (p := 1 - (x + y) / N) (q := (1 - x / N) * (1 - y / N))
    (by grind) (by grind) (by grind) n
  rw [mul_pow] at h
  have he : N * ((1 - x / N) * (1 - y / N) - (1 - (x + y) / N)) = x * y / N := by
    rw [hsum]
    grind
  rw [he] at h
  exact h

private theorem surv_unit {x : R} {n : Nat} (hn : 0 < (n : R))
    (hx : 0 ≤ x) (hx' : x ≤ (n : R)) :
    0 ≤ survival n x ∧ survival n x ≤ 1 := by
  have hu : x / (n : R) ≤ 1 := by
    apply unmul (z := (n : R)) _ hn
    rw [Field.div_mul_cancel (by grind), Semiring.one_mul]
    exact hx'
  have := div_nonneg hx hn
  exact pow_unit (by grind) (by grind) n

/-- Propagate two marginal approximation errors to the joint survival. -/
theorem joint_error {x y u v δ : R} {n : Nat} (hn : 0 < (n : R))
    (hx : 0 ≤ x) (hy : 0 ≤ y) (hxy : x + y ≤ (n : R))
    (hu : 0 ≤ u) (hu' : u ≤ 1)
    (ha : -δ ≤ survival n x - u ∧ survival n x - u ≤ δ)
    (hb : -δ ≤ survival n y - v ∧ survival n y - v ≤ δ) :
    -2 * δ - x * y / (n : R) ≤ survival n (x + y) - u * v ∧
    survival n (x + y) - u * v ≤ 2 * δ := by
  have h := survival_gap hn hx hy hxy
  have hs := surv_unit hn hy (by grind)
  have h₁ := OrderedRing.mul_le_mul_of_nonneg_right ha.1 hs.1
  have h₂ := OrderedRing.mul_le_mul_of_nonneg_right ha.2 hs.1
  have h₃ := OrderedRing.mul_le_mul_of_nonneg_right hb.1 hu
  have h₄ := OrderedRing.mul_le_mul_of_nonneg_right hb.2 hu
  have h₅ := OrderedRing.mul_le_mul_of_nonneg_left hu' (show 0 ≤ δ by grind)
  have h₆ := OrderedRing.mul_le_mul_of_nonneg_left hs.2 (show 0 ≤ δ by grind)
  grind

/-- Epsilon definition for sequences, using only Std. -/
def converges (f : Nat → R) (a : R) : Prop :=
  ∀ δ : R, 0 < δ → ∃ k : Nat, ∀ n ≥ k, -δ ≤ f n - a ∧ f n - a ≤ δ

/-- Two scalar limits at x and y force the product limit at x + y.
In particular the scalar exponential limits imply joint factorization. -/
theorem joint_limit (arch : ∀ r : R, ∃ k : Nat, r ≤ (k : R))
    {x y u v : R} (hx : 0 ≤ x) (hy : 0 ≤ y)
    (hu : 0 ≤ u) (hu' : u ≤ 1)
    (ha : converges (fun n => survival n x) u)
    (hb : converges (fun n => survival n y) v) :
    converges (fun n => survival n (x + y)) (u * v) := by
  intro ε he
  let δ := ε / 3
  have hd : δ * 3 = ε := Field.div_mul_cancel (by grind)
  have hp : 0 < δ := by grind
  obtain ⟨i, hi⟩ := ha δ hp
  obtain ⟨j, hj⟩ := hb δ hp
  obtain ⟨k, hk⟩ := arch (x + y)
  obtain ⟨l, hl⟩ := arch (x * y / δ)
  refine ⟨i + j + k + l + 1, ?_⟩
  intro n hn
  have hn' : 0 < (n : R) := by
    have := OrderedRing.natCast_lt_natCast_of_lt (R := R) 0 n (by omega)
    rw [Semiring.natCast_zero] at this
    exact this
  have hxy := Std.le_trans hk (OrderedRing.natCast_le_natCast_of_le k n (by omega))
  have he' := Std.le_trans hl (OrderedRing.natCast_le_natCast_of_le l n (by omega))
  have hδ := OrderedRing.mul_le_mul_of_nonneg_right he' (show 0 ≤ δ by grind)
  rw [Field.div_mul_cancel (by grind)] at hδ
  have hsmall : x * y / (n : R) ≤ δ := by
    apply unmul _ hn'
    rw [Field.div_mul_cancel (by grind), CommSemiring.mul_comm δ]
    exact hδ
  have hjoint := joint_error hn' hx hy hxy hu hu' (hi n (by omega)) (hj n (by omega))
  grind

/-- Take W = N^t and C = −Tᵣ(1−p). The remainder bound is uniform in the
shape t ≤ 1, including sequences for which W / N has a nonzero limit. -/
theorem correction_bound {N p C W : R} (hn : 0 < N) (hp : 0 ≤ p)
    (hp' : 2 * p ≤ 1) (hc : p ≤ C) (hc' : (1 - p) * C ≤ p)
    (hw : 0 ≤ W) (hw' : W ≤ N) :
    0 ≤ W * C - (W / N) * (N * p) ∧
    W * C - (W / N) * (N * p) ≤ 2 * (N * p)^2 / N := by
  have he := Field.div_mul_cancel (x := W) (show N ≠ 0 by grind)
  have hs := OrderedRing.mul_nonneg hp hp
  have hu := OrderedRing.mul_le_mul_of_nonneg_right hp' (show 0 ≤ C - p by grind)
  have hub := OrderedRing.mul_le_mul_of_nonneg_left (show C - p ≤ 2 * p * p by grind) hw
  have hl := OrderedRing.mul_le_mul_of_nonneg_left hc hw
  have hr := OrderedRing.mul_le_mul_of_nonneg_right hw' hs
  have hq : 2 * (N * p)^2 / N = 2 * N * p * p := by
    have ht := Field.div_mul_cancel (x := 2 * (N * p)^2) (show N ≠ 0 by grind)
    grind
  rw [← Semiring.mul_assoc (W / N) N p, he, hq]
  grind

/-- When t = 1, the centered and scaled extreme is within 2(N p)^2 / N
of 2 N p − 1. This includes the factor two at a contact edge. -/
theorem contact_bound {N p C : R} (hn : 0 < N) (hp : 0 ≤ p)
    (hp' : 2 * p ≤ 1) (hc : p ≤ C) (hc' : (1 - p) * C ≤ p) :
    0 ≤ N * ((p - 1) + C - (1 / N - 1)) - (2 * (N * p) - 1) ∧
    N * ((p - 1) + C - (1 / N - 1)) - (2 * (N * p) - 1) ≤ 2 * (N * p)^2 / N := by
  have hh := correction_bound hn hp hp' hc hc' (show 0 ≤ N by grind) (show N ≤ N by grind)
  have h₁ : N / N = 1 := by rw [Field.div_eq_mul_inv, Field.mul_inv_cancel (by grind)]
  rw [h₁, Semiring.one_mul] at hh
  have h₂ := Field.div_mul_cancel (x := (1 : R)) (show N ≠ 0 by grind)
  have h₃ : N * ((p - 1) + C - (1 / N - 1)) - (2 * (N * p) - 1) = N * C - N * p := by grind
  rw [h₃]
  exact hh

end UnivariateML.FKML.Extremes
