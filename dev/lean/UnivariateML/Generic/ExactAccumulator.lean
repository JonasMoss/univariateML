module

public import UnivariateML.Generic.Rounding
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-width accumulation on a dyadic grid

## Deviations
The model uses natural-number division and remainder for a carry step.
Inputs are already unpacked. No claim is made about C++ evaluation,
the instruction sequence producing products or the word-search loop.
-/

@[expose] public section

namespace UnivariateML.Generic.ExactAccumulator

/-- Least significant digit first. -/
def value (b : ℕ) : List ℕ → ℕ
  | [] => 0
  | d :: ds => d + b * value b ds

/-- Ripple addition, discarding the carry beyond the allocated digits. -/
def add (b : ℕ) (v : ℕ) : List ℕ → List ℕ
  | [] => []
  | d :: ds => (d + v) % b :: add b ((d + v) / b) ds

theorem add_length (b v : ℕ) (ds : List ℕ) : (add b v ds).length = ds.length := by
  induction ds generalizing v <;> simp_all [add]

theorem add_exact {b : ℕ} (hb : 0 < b) (ds : List ℕ) (v : ℕ)
    (h : value b ds + v < b ^ ds.length) :
    value b (add b v ds) = value b ds + v := by
  induction ds generalizing v with
  | nil => simp [value] at h; simp [add, value, h]
  | cons d ds ih =>
    simp only [value, List.length_cons, pow_succ] at h
    have ht : value b ds + (d + v) / b < b ^ ds.length := by
      rw [← Nat.mul_add_div hb]
      exact (Nat.div_lt_iff_lt_mul hb).mpr (by simpa [add_assoc, add_comm, add_left_comm] using h)
    rw [add, value, ih _ ht, mul_add, value]
    have := Nat.mod_add_div (d + v) b
    omega

def accumulate (b width : ℕ) (xs : List ℕ) : List ℕ :=
  xs.foldr (add b) (List.replicate width 0)

theorem accumulate_exact {b : ℕ} (hb : 0 < b) (width : ℕ) (xs : List ℕ)
    (h : xs.sum < b ^ width) :
    (accumulate b width xs).length = width ∧ value b (accumulate b width xs) = xs.sum := by
  induction xs with
  | nil =>
    have hz : value b (List.replicate width 0) = 0 := by
      clear h
      induction width <;> simp_all [List.replicate_succ, value]
    simp [accumulate, hz]
  | cons v xs ih =>
    rw [List.sum_cons] at h
    obtain ⟨hlen, he⟩ := ih (by omega)
    change (add b v (accumulate b width xs)).length = width ∧
      value b (add b v (accumulate b width xs)) = v + xs.sum
    rw [add_length, add_exact hb _ _ (by rw [hlen, he, add_comm]; exact h), he, add_comm]
    exact ⟨hlen, rfl⟩

variable {n : ℕ}

/-- 72 base-2 ^ 64 digits, as in the exact normal pilot. -/
def total (f : Fin n → ℕ) : ℕ :=
  value (2 ^ 64) (accumulate (2 ^ 64) 72 (List.ofFn f))

set_option exponentiation.threshold 5000 in
theorem total_exact (hn : n < 2 ^ 64) (f : Fin n → ℕ)
    (hf : ∀ i, f i ≤ 2 ^ 4196) : total f = ∑ i, f i := by
  have h : (List.ofFn f).sum < (2 ^ 64) ^ 72 := by
    rw [List.sum_ofFn]
    calc
      _ ≤ n * 2 ^ 4196 := by
        simpa using Finset.sum_le_card_nsmul Finset.univ f (2 ^ 4196) (fun i _ ↦ hf i)
      _ ≤ 2 ^ 64 * 2 ^ 4196 := Nat.mul_le_mul_right _ hn.le
      _ < (2 ^ 64) ^ 72 := by
        rw [← pow_add, ← pow_mul]
        exact pow_lt_pow_right₀ (by decide) (by decide)
  exact (accumulate_exact (by decide) _ _ h).2.trans List.sum_ofFn

def signed (x : Fin n → ℤ) : ℤ :=
  (total (fun i ↦ (x i).toNat) : ℤ) - total (fun i ↦ (-x i).toNat)

def squares (x : Fin n → ℤ) : ℤ :=
  total (fun i ↦ (x i).natAbs ^ 2)

set_option exponentiation.threshold 5000 in
theorem moments (hn : n < 2 ^ 64) (x : Fin n → ℤ) (hx : ∀ i, (x i).natAbs < 2 ^ 2098) :
    signed x = ∑ i, x i ∧ squares x = ∑ i, x i ^ 2 := by
  have aux (z : ℤ) : z.toNat ≤ z.natAbs := by omega
  have hb (i) : (x i).natAbs ≤ 2 ^ 4196 :=
    (hx i).le.trans (Nat.pow_le_pow_right (by decide) (by decide))
  constructor
  · unfold signed
    rw [total_exact hn _ (fun i ↦ le_trans (aux _) (hb i)),
      total_exact hn _ (fun i ↦ le_trans (aux _) (by simpa using hb i))]
    push_cast
    rw [← Finset.sum_sub_distrib]
    exact Finset.sum_congr rfl fun i _ ↦ Int.toNat_sub_toNat_neg _
  · unfold squares
    rw [total_exact hn _ (fun i ↦ by
      rw [show 4196 = 2098 * 2 by decide]
      rw [pow_mul]
      exact Nat.pow_le_pow_left (hx i).le 2)]
    simp

/-- For consecutive grid points, the odd lower significand gives the tie
to its even successor. The step is expressed in half-grid units. -/
theorem prefer_upper {h : ℝ} (hh : 0 < h) (m s : ℕ) (v : ℝ) :
    let lo := (m : ℝ) * 2 ^ s * (2 * h)
    let hi := ((m : ℝ) + 1) * 2 ^ s * (2 * h)
    let cut := (2 * (m : ℝ) + 1) * 2 ^ s * h
    (cut < v ∨ cut = v ∧ m % 2 = 1) ↔
      ((v - hi) ^ 2 < (v - lo) ^ 2 ∨ (v - hi) ^ 2 = (v - lo) ^ 2 ∧ (m + 1) % 2 = 0) := by
  intro lo hi cut
  have step : 0 < hi - lo := by
    dsimp [hi, lo]
    rw [add_mul, add_mul, add_sub_cancel_left]
    positivity
  have diff : (v - lo) ^ 2 - (v - hi) ^ 2 = (hi - lo) * 2 * (v - cut) := by
    dsimp [lo, hi, cut]
    ring
  have hp : 0 < (hi - lo) * 2 := by positivity
  have parity : m % 2 = 1 ↔ (m + 1) % 2 = 0 := by omega
  rw [parity, ← sub_pos (a := (v - lo) ^ 2), eq_comm (a := (v - hi) ^ 2),
    ← sub_eq_zero (a := (v - lo) ^ 2), diff, mul_pos_iff_of_pos_left hp, sub_pos, mul_eq_zero,
    or_iff_right hp.ne', sub_eq_zero, eq_comm (a := v)]

/-- Integer bounds in half-grid units. The flags permit asymmetric ownership at zero. -/
def accepts (a l u : ℤ) (left right : Prop) : Prop :=
  (l < a ∨ l = a ∧ left) ∧ (a < u ∨ a = u ∧ right)

/-- Sign comparison after clearing a positive denominator. -/
theorem linear_cell {v h : ℝ} {a d l u : ℤ} {left right : Prop}
    (hh : 0 < h) (hd : 0 < d) (hv : v * d = a * h)
    (ok : accepts a (l * d) (u * d) left right) :
    v ∈ Rounding.cell (l * h) (u * h) left right := by
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  unfold accepts at ok
  have ok' : ((l : ℝ) * d < a ∨ (l : ℝ) * d = a ∧ left) ∧
      ((a : ℝ) < u * d ∨ (a : ℝ) = u * d ∧ right) := by exact_mod_cast ok
  change (_ ∨ _ ∧ _) ∧ (_ ∨ _ ∧ _)
  constructor
  · rw [← mul_lt_mul_iff_left₀ hd', ← mul_left_inj' hd'.ne', hv, mul_right_comm (l : ℝ) h,
      mul_lt_mul_iff_left₀ hh, mul_left_inj' hh.ne']
    exact ok'.1
  · rw [← mul_lt_mul_iff_left₀ hd', ← mul_left_inj' hd'.ne', hv, mul_right_comm (u:ℝ) h,
      mul_lt_mul_iff_left₀ hh, mul_left_inj' hh.ne']
    exact ok'.2

/-- Squared cuts only apply to nonnegative endpoints and targets. -/
theorem square_cell {v h : ℝ} {a d l u : ℤ} {left right : Prop}
    (hh : 0 < h) (hd : 0 < d) (hl : 0 ≤ l) (hu : 0 ≤ u) (hv : 0 ≤ v)
    (he : v ^ 2 * d = a * h ^ 2)
    (ok : accepts a (l ^ 2 * d) (u ^ 2 * d) left right) :
    v ∈ Rounding.cell (l * h) (u * h) left right := by
  have hs := linear_cell (pow_pos hh 2) hd he ok
  have hl' : 0 ≤ (l : ℝ) * h := by positivity
  have hu' : 0 ≤ (u:ℝ) * h := by positivity
  simp only [Rounding.cell, Set.mem_ofPred_eq, Int.cast_pow, ← mul_pow,
    sq_lt_sq₀ hl' hv, sq_lt_sq₀ hv hu', sq_eq_sq₀ hl' hv, sq_eq_sq₀ hv hu'] at hs
  exact hs

end UnivariateML.Generic.ExactAccumulator
