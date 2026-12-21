module

public import UnivariateML.Generic.ExactAccumulator
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Unsigned little-endian magnitudes

## Deviations
Words are bounded naturals with explicit modular arithmetic, and lists
model fixed arrays. Shifts use multiplication and division by powers of two.
Theorems cover mathematical operations under capacity and ordering hypotheses.
They do not verify C++ evaluation, object layout or index arithmetic.
-/

@[expose] public section

namespace UnivariateML.Generic.FixedMagnitude

open ExactAccumulator (value)

abbrev base : ℕ := 2 ^ 64

def Valid (xs : List ℕ) := ∀ x ∈ xs, x < base

private theorem cons_valid {x : ℕ} {xs : List ℕ} :
    Valid (x :: xs) ↔ x < base ∧ Valid xs := by simp [Valid]

def carry (x v : ℕ) : ℕ := if (x + v) % base < x then 1 else 0

theorem carry_eq {x v : ℕ} (hx : x < base) (hv : v < base) :
    carry x v = (x + v) / base := by
  unfold carry base at *
  split <;> omega

/-- Offset in whole words. Propagating zero leaves every valid word unchanged. -/
def addAt (i v : ℕ) (xs : List ℕ) : List ℕ :=
  match xs with
  | [] => []
  | x :: tail =>
    match i with
    | 0 => (x + v) % base :: addAt 0 (carry x v) tail
    | k + 1 => x :: addAt k v tail

theorem addAt_length (i v : ℕ) (xs : List ℕ) : (addAt i v xs).length = xs.length := by
  induction xs generalizing i v with
  | nil => rfl
  | cons x xs ih => cases i <;> simp [addAt, ih]

theorem addAt_valid {xs : List ℕ} (hx : Valid xs) (i v : ℕ) : Valid (addAt i v xs) := by
  induction xs generalizing i v with
  | nil => exact hx
  | cons x xs ih =>
    obtain ⟨head, tail⟩ := cons_valid.mp hx
    cases i with
    | zero => exact cons_valid.mpr ⟨Nat.mod_lt _ (by decide), ih tail _ _⟩
    | succ i => exact cons_valid.mpr ⟨head, ih tail _ _⟩

theorem addAt_zero {xs : List ℕ} (hx : Valid xs) {v : ℕ} (hv : v < base) :
    addAt 0 v xs = ExactAccumulator.add base v xs := by
  induction xs generalizing v with
  | nil => rfl
  | cons x xs ih =>
    obtain ⟨head, tail⟩ := cons_valid.mp hx
    have hc : carry x v < base := by unfold carry; split <;> decide
    rw [addAt, ExactAccumulator.add, ih tail hc, carry_eq head hv]

/-- Pending word when the loop reaches the end of storage. -/
def pending (i v : ℕ) (xs : List ℕ) : ℕ :=
  match xs with
  | [] => v
  | x :: tail =>
    match i with
    | 0 => pending 0 (carry x v) tail
    | k + 1 => pending k v tail

theorem addAt_no_overflow {xs : List ℕ} (hx : Valid xs) (i : ℕ) {v : ℕ} (hv : v < base)
    (fits : value base xs + v * base ^ i < base ^ xs.length) :
    pending i v xs = 0 ∧ value base (addAt i v xs) = value base xs + v * base ^ i := by
  induction xs generalizing i v with
  | nil =>
    simp only [value, List.length_nil, pow_zero, zero_add] at fits
    have hz : v = 0 := by
      by_contra! hn
      have : 0 < v * base ^ i := by positivity
      omega
    simp [hz, pending, addAt, value]
  | cons x xs ih =>
    obtain ⟨head, tail⟩ := cons_valid.mp hx
    rw [value, List.length_cons, pow_succ base xs.length] at fits
    cases i with
    | zero =>
      have hc : carry x v < base := by unfold carry; split <;> decide
      have eq : (x + v) % base + base * carry x v = x + v := by
        rw [carry_eq head hv, Nat.mod_add_div]
      simp only [pow_zero, mul_one] at fits
      have hs : value base xs + carry x v * base ^ 0 < base ^ xs.length := by
        simp only [pow_zero, mul_one]
        apply Nat.lt_of_mul_lt_mul_left (a := base)
        rw [mul_add]
        rw [mul_comm (base ^ xs.length)] at fits
        omega
      obtain ⟨hz, he⟩ := ih tail 0 hc hs
      refine ⟨hz, ?_⟩
      rw [addAt, value, he, value, pow_zero, mul_one, mul_one, mul_add]
      omega
    | succ i =>
      rw [pow_succ base i, ← mul_assoc] at fits
      have hs : value base xs + v * base ^ i < base ^ xs.length := by
        apply Nat.lt_of_mul_lt_mul_right (a := base)
        rw [add_mul, mul_comm (value base xs)]
        omega
      obtain ⟨hz, he⟩ := ih tail i hv hs
      refine ⟨hz, ?_⟩
      rw [addAt, value, he, value, pow_succ base i]
      ring

theorem addAt_exact {xs : List ℕ} (hx : Valid xs) (i : ℕ) {v : ℕ} (hv : v < base)
    (fits : value base xs + v * base ^ i < base ^ xs.length) :
    value base (addAt i v xs) = value base xs + v * base ^ i :=
  (addAt_no_overflow hx i hv fits).2

def low (v s : ℕ) := (v * 2 ^ s) % base
def high (v s : ℕ) := v / 2 ^ (64 - s)

theorem split_word (v : ℕ) {s : ℕ} (hs : s < 64) :
    low v s + base * high v s = v * 2 ^ s := by
  have eq : high v s = v * 2 ^ s / base := by
    have b : base = 2 ^ (64 - s) * 2 ^ s := by
      rw [← pow_add, Nat.sub_add_cancel hs.le]
    rw [b, Nat.mul_div_mul_right _ _ (by positivity), high]
  rw [eq, low, Nat.mod_add_div]

/-- Offset in bits. The high part is zero for aligned input. -/
def deposit (bit v : ℕ) (xs : List ℕ) : List ℕ :=
  addAt (bit / 64 + 1) (high v (bit % 64)) (addAt (bit / 64) (low v (bit % 64)) xs)

theorem deposit_exact {xs : List ℕ} (hx : Valid xs) (bit : ℕ) {v : ℕ} (hv : v < base)
    (fits : value base xs + v * 2 ^ bit < base ^ xs.length) :
    Valid (deposit bit v xs) ∧ (deposit bit v xs).length = xs.length ∧
    value base (deposit bit v xs) = value base xs + v * 2 ^ bit := by
  have hl : low v (bit % 64) < base := Nat.mod_lt _ (by decide)
  have hh : high v (bit % 64) < base := lt_of_le_of_lt (Nat.div_le_self _ _) hv
  have eq : v * 2 ^ bit =
      low v (bit % 64) * base ^ (bit / 64) + high v (bit % 64) * base ^ (bit / 64 + 1) := by
    calc
      _ = v * 2 ^ (bit % 64) * base ^ (bit / 64) := by
        unfold base
        rw [mul_assoc, ← pow_mul, ← pow_add, Nat.mod_add_div]
      _ = _ := by
        rw [← split_word v (Nat.mod_lt bit (by decide : 0 < 64)), pow_succ base (bit / 64)]
        ring
  rw [eq, ← add_assoc] at fits ⊢
  have he := addAt_exact hx (bit / 64) hl (by omega)
  unfold deposit
  refine ⟨addAt_valid (addAt_valid hx _ _) _ _, by rw [addAt_length, addAt_length], ?_⟩
  rw [addAt_exact (addAt_valid hx _ _) _ hh (by rw [addAt_length, he]; exact fits), he]

def order (x y : ℕ) : ℤ := if x > y then 1 else if x < y then -1 else 0

/-- Consult the most significant differing word. -/
def compareWords : List ℕ → List ℕ → ℤ
  | x :: xs, y :: ys =>
    let top := compareWords xs ys
    if top = 0 then order x y else top
  | _, _ => 0

theorem compare_exact {xs ys : List ℕ} (hx : Valid xs) (hy : Valid ys)
    (len : xs.length = ys.length) :
    compareWords xs ys = order (value base xs) (value base ys) := by
  induction xs generalizing ys with
  | nil => cases ys <;> simp_all [order, compareWords, value]
  | cons x xs ih =>
    cases ys with
    | nil => simp at len
    | cons y ys =>
      obtain ⟨xx, xt⟩ := cons_valid.mp hx
      obtain ⟨yy, yt⟩ := cons_valid.mp hy
      rw [compareWords, ih xt yt (by simpa using len), value, value]
      unfold order
      norm_num only [base] at *
      split_ifs <;> omega

def subWord (x y : ℕ) := (base + x - y) % base
def borrow (x y c : ℕ) : ℕ := if x < y ∨ subWord x y < c then 1 else 0

theorem subWord_exact {x y c : ℕ} (hx : x < base) (hy : y < base) (hc : c ≤ 1) :
    subWord (subWord x y) c + y + c = x + base * borrow x y c := by
  unfold borrow subWord base at *
  split <;> omega

/-- Return the digits and the final borrow bit. -/
def subtractWords : List ℕ → List ℕ → ℕ → List ℕ × ℕ
  | x :: xs, y :: ys, c =>
    let rest := subtractWords xs ys (borrow x y c)
    (subWord (subWord x y) c :: rest.1, rest.2)
  | _, _, c => ([], c)

theorem difference_exact {xs ys : List ℕ} (hx : Valid xs) (hy : Valid ys)
    (len : xs.length = ys.length) {c : ℕ} (hc : c ≤ 1)
    (le : value base ys + c ≤ value base xs) :
    let result := subtractWords xs ys c
    result.2 = 0 ∧ Valid result.1 ∧ result.1.length = xs.length ∧
      value base result.1 = value base xs - (value base ys + c) := by
  induction xs generalizing ys c with
  | nil =>
    cases ys with
    | cons => simp at len
    | nil =>
      simp [value] at le
      simp [le, subtractWords, Valid, value]
  | cons x xs ih =>
    cases ys with
    | nil => simp at len
    | cons y ys =>
      obtain ⟨xx, xt⟩ := cons_valid.mp hx
      obtain ⟨yy, yt⟩ := cons_valid.mp hy
      have eq := subWord_exact xx yy hc
      have digit : subWord (subWord x y) c < base := Nat.mod_lt _ (by decide)
      have bit : borrow x y c ≤ 1 := by unfold borrow; split <;> decide
      rw [value, value] at le
      have rest : value base ys + borrow x y c ≤ value base xs := by
        norm_num only [base] at *
        omega
      obtain ⟨hz, hv, hl, he⟩ := ih xt yt (by simpa using len) bit rest
      simp only [subtractWords, List.length_cons, value, cons_valid]
      exact ⟨hz, ⟨digit, hv⟩, by rw [hl], by norm_num only [base] at *; omega⟩

end UnivariateML.Generic.FixedMagnitude
