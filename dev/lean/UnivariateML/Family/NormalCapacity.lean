module

public import UnivariateML.Generic.Binary64
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Capacity of the joint normal integer comparisons

## Deviations
These bounds concern the exact mathematical operands for finite words.
They do not identify the C++ operations with their Lean models.
-/

@[expose] public section

namespace UnivariateML.Normal.Capacity

open UnivariateML.Generic.Binary64 UnivariateML.Generic.ExactAccumulator

def Fits (x : ℕ) : Prop := x < (2 ^ 64) ^ 72

private theorem fits_of_le {x k : ℕ} (h : x ≤ 2 ^ k) (hk : k < 64 * 72) : Fits x := by
  unfold Fits
  rw [← pow_mul]
  exact h.trans_lt (pow_lt_pow_right₀ (by decide) hk)

private theorem product {x y i j : ℕ} (hx : x ≤ 2 ^ i) (hy : y ≤ 2 ^ j) :
    x * y ≤ 2 ^ (i + j) := by
  rw [pow_add]
  exact Nat.mul_le_mul hx hy

private theorem square {x i : ℕ} (hx : x ≤ 2 ^ i) : x ^ 2 ≤ 2 ^ (i + i) := by
  rw [sq]
  exact product hx hx

variable {n : ℕ}

/-- A cut significand fits a single word before the shift. -/
theorem unpack_bounds {w : ℕ} (hw : w < stop) :
    mantissa w < 2 ^ 53 ∧ 2 * mantissa w + 1 < 2 ^ 64 ∧ shift w ≤ 2045 := by
  unfold mantissa shift exponent
  unfold stop at hw
  split <;> omega

set_option exponentiation.threshold 5000 in
theorem cut_bound {w : ℕ} (hw : w < stop) : cut w ≤ 2 ^ 2099 := by
  have hu := grid_strict.monotone (show w + 1 ≤ stop from hw)
  have hl := grid_strict.monotone hw.le
  rw [Generic.Binary64.midpoint, show 2099 = 2098 + 1 by decide, pow_succ, ← overflow, mul_two]
  exact Nat.add_le_add hl hu

set_option exponentiation.threshold 5000 in
/-- The subtraction cannot borrow past the most significant word. -/
theorem variance_order (hn : n < 2 ^ 64) (z : Fin n → ℤ)
    (hz : ∀ i, (z i).natAbs < 2 ^ 2098) :
    (signed z).natAbs ^ 2 ≤ n * (squares z).toNat := by
  obtain ⟨hs, hq⟩ := moments hn z hz
  have h : signed z ^ 2 ≤ (n : ℤ) * squares z := by
    rw [hs, hq]
    simpa using Finset.sum_mul_sq_le_sq_mul_sq Finset.univ (fun _ : Fin n ↦ (1 : ℤ)) z
  have hq0 : 0 ≤ squares z := by unfold squares; positivity
  have h' : ((signed z).natAbs : ℤ) ^ 2 ≤ (n : ℤ) * (squares z).toNat := by
    rw [Int.natCast_natAbs, sq_abs, Int.toNat_of_nonneg hq0]
    exact h
  exact_mod_cast h'

set_option exponentiation.threshold 5000 in
theorem normal_bounds (hn : n < 2 ^ 64) (data : Fin n → ℕ)
    (hf : ∀ i, finite (data i)) {w : ℕ} (hw : w < stop) :
    let z := coord ∘ data
    let s := (signed z).natAbs
    let q := (squares z).toNat
    let k := cut w
    s ^ 2 ≤ n * q ∧ Fits (n * q) ∧ Fits (s ^ 2) ∧ Fits (n ^ 2) ∧ Fits (k ^ 2) ∧
    Fits (2 * s) ∧ Fits (n * k) ∧ Fits (4 * (n * q - s ^ 2)) ∧ Fits (n ^ 2 * k ^ 2) := by
  intro z s q k
  have hz (i) : (z i).natAbs < 2 ^ 2098 := coord_bound (hf i)
  have order : s ^ 2 ≤ n * q := variance_order hn z hz
  have b (i) : (z i).natAbs ^ 2 ≤ 2 ^ 4196 := square (hz i).le
  have hq : q ≤ 2 ^ (64 + 4196) := by
    change total (fun i ↦ (z i).natAbs ^ 2) ≤ _
    rw [total_exact hn _ b]
    apply le_trans _ (product hn.le (le_refl (2 ^ 4196)))
    simpa using Finset.sum_le_card_nsmul Finset.univ (fun i ↦ (z i).natAbs ^ 2)
      (2 ^ 4196) (fun i _ ↦ b i)
  have nq := product hn.le hq
  have ss := order.trans nq
  have small : s ≤ 2 ^ (64 + (64 + 4196)) := (Nat.le_self_pow (by decide) s).trans ss
  have hk : k ≤ 2 ^ 2099 := cut_bound hw
  exact ⟨order, fits_of_le nq (by decide), fits_of_le ss (by decide),
    fits_of_le (square hn.le) (by decide), fits_of_le (square hk) (by decide),
    fits_of_le (product (by decide : 2 ≤ 2 ^ 1) small) (by decide),
    fits_of_le (product hn.le hk) (by decide),
    fits_of_le (product (by decide : 4 ≤ 2 ^ 2) ((Nat.sub_le _ _).trans nq)) (by decide),
    fits_of_le (product (square hn.le) (square hk)) (by decide)⟩

end UnivariateML.Normal.Capacity
