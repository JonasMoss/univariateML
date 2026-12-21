module

public import UnivariateML.Generic.ExactAccumulator
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binary64 words and rounding cells

## Deviations
Natural numbers model words. Fields use quotient and remainder. The magnitude
at the infinity sentinel denotes the virtual successor for overflow comparisons.
No assertion about machine execution or the C++ object representation is made.
-/

@[expose] public section

namespace UnivariateML.Generic.Binary64

abbrev stop : ℕ := 2047 * 2 ^ 52
def exponent (w : ℕ) := w / 2 ^ 52
def mantissa (w : ℕ) := w % 2 ^ 52 + if exponent w = 0 then 0 else 2 ^ 52
def shift (w : ℕ) := exponent w - 1
def grid (w : ℕ) := mantissa w * 2 ^ shift w
def cut (w : ℕ) := (2 * mantissa w + 1) * 2 ^ shift w
def mag (w : ℕ) := w % 2 ^ 63
def finite (w : ℕ) := w < 2 ^ 64 ∧ mag w < stop
def coord (w : ℕ) : ℤ :=
  if w < 2 ^ 63 then grid (mag w) else -(grid (mag w) : ℤ)

theorem fields (w : ℕ) :
    exponent (mag w) = w / 2 ^ 52 % 2048 ∧ mag w % 2 ^ 52 = w % 2 ^ 52 := by
  unfold exponent mag
  omega

theorem unpack (w : ℕ) :
    exponent (mag w) = ((w >>> 52) &&& 2047) ∧
    mag w % 2 ^ 52 = (w &&& (2 ^ 52 - 1)) ∧
    mag w % 2 = (w &&& 1) := by
  rw [Nat.shiftRight_eq_div_pow, show 2047 = 2 ^ 11 - 1 by decide,
    Nat.and_two_pow_sub_one_eq_mod, Nat.and_two_pow_sub_one_eq_mod,
    show w &&& 1 = w % 2 from Nat.and_two_pow_sub_one_eq_mod w 1]
  exact ⟨(fields w).1, (fields w).2, by unfold mag; omega⟩

theorem parity (w : ℕ) : mantissa w % 2 = w % 2 := by
  unfold mantissa
  split <;> omega

/-- Includes the subnormal boundary and changes of binade. -/
theorem successor (w : ℕ) : grid (w + 1) = (mantissa w + 1) * 2 ^ shift w := by
  unfold grid mantissa shift exponent
  by_cases e : (w + 1) / 2 ^ 52 = w / 2 ^ 52
  · rw [e, show (w + 1) % 2 ^ 52 = w % 2 ^ 52 + 1 by omega]
    ring
  rw [show (w + 1) / 2 ^ 52 = w / 2 ^ 52 + 1 by omega,
    show (w + 1) % 2 ^ 52 = 0 by omega,
    show w % 2 ^ 52 = 2 ^ 52 - 1 by omega]
  simp only [Nat.add_sub_cancel, Nat.succ_ne_zero, ↓reduceIte, zero_add]
  split
  · rename_i h
    rw [h]
    norm_num
  · rename_i h
    conv => lhs; rhs; rw [show w / 2 ^ 52 = w / 2 ^ 52 - 1 + 1 by omega, pow_succ]
    ring

theorem grid_strict : StrictMono grid := by
  apply strictMono_nat_of_lt_succ
  intro w
  rw [successor, grid, add_mul, one_mul]
  exact Nat.lt_add_of_pos_right (by positivity)

theorem midpoint (w : ℕ) : cut w = grid w + grid (w + 1) := by
  rw [successor, grid, cut]
  ring

set_option exponentiation.threshold 5000 in
theorem overflow : grid stop = 2 ^ 2098 := by
  unfold grid
  rw [show mantissa stop = 2 ^ 52 by decide, show shift stop = 2046 by decide, ← pow_add]

set_option exponentiation.threshold 5000 in
theorem coord_bound {w : ℕ} (hw : finite w) : (coord w).natAbs < 2 ^ 2098 := by
  have h := grid_strict hw.2
  rw [overflow] at h
  unfold coord
  split <;> simpa using h

def lower (w : ℕ) := if w = 0 then 0 else cut (w - 1)
def point (h : ℝ) (w : ℕ) := (grid w : ℝ) * (2 * h)

/-- Compete against every magnitude, including the virtual overflow point. -/
def nearest (h v : ℝ) (w : ℕ) : Prop :=
  ∀ j ≤ stop, j ≠ w →
    (v - point h w) ^ 2 < (v - point h j) ^ 2 ∨
    (v - point h w) ^ 2 = (v - point h j) ^ 2 ∧ w % 2 = 0 ∧ j % 2 = 1

theorem point_strict {h : ℝ} (hh : 0 < h) : StrictMono (point h) := by
  intro i j hij
  exact mul_lt_mul_of_pos_right (by exact_mod_cast grid_strict hij) (by positivity)

theorem cut_value (h : ℝ) (w : ℕ) :
    (cut w : ℝ) * h = (point h w + point h (w + 1)) / 2 := by
  rw [midpoint, Nat.cast_add]
  unfold point
  ring

private theorem closer {a b v : ℝ} (hab : a < b) :
    ((v - a) ^ 2 < (v - b) ^ 2 ↔ v < (a + b) / 2) ∧
    ((v - b) ^ 2 < (v - a) ^ 2 ↔ (a + b) / 2 < v) ∧
    ((v - a) ^ 2 = (v - b) ^ 2 ↔ v = (a + b) / 2) := by
  have d : (v - b) ^ 2 - (v - a) ^ 2 = (b - a) * (a + b - 2 * v) := by ring
  have hp := sub_pos.mpr hab
  rw [← sub_pos (a := (v - b) ^ 2), ← sub_neg (a := (v - b) ^ 2),
    eq_comm (a := (v - a) ^ 2), ← sub_eq_zero (a := (v - b) ^ 2), d,
    mul_pos_iff_of_pos_left hp, mul_neg_iff, mul_eq_zero, or_iff_right hp.ne']
  simp only [hp, not_lt_of_ge hp.le, true_and, false_and, or_false]
  constructor
  · constructor <;> intro hv <;> linarith
  constructor <;> constructor <;> intro hv <;> linarith

theorem cell_nearest {h v : ℝ} (hh : 0 < h) {w : ℕ}
    (ok : v ∈ Rounding.cell (lower w * h) (cut w * h) (w % 2 = 0) (w % 2 = 0)) :
    nearest h v w := by
  have mono := point_strict hh
  intro j _ hj
  rcases hj.lt_or_gt with lt | gt
  · have hw : w ≠ 0 := by omega
    have hl := ok.1
    rw [lower, ite_eq_right hw, cut_value, show w - 1 + 1 = w by omega] at hl
    have hm := mono.monotone (show j ≤ w - 1 by omega)
    obtain ⟨_, hlt, heq⟩ := closer (v := v) (mono lt)
    rw [hlt, eq_comm (a := (v - point h w) ^ 2), heq]
    rcases hl with hl | ⟨hl, even⟩
    · left; linarith
    by_cases je : j = w - 1
    · right; exact ⟨by rw [je, hl], even, by omega⟩
    have := mono (show j < w - 1 by omega)
    left; linarith
  · have hu := ok.2
    rw [cut_value] at hu
    have hm := mono.monotone (show w + 1 ≤ j by omega)
    obtain ⟨hlt, _, heq⟩ := closer (v := v) (mono gt)
    rw [hlt, heq]
    rcases hu with hu | ⟨hu, even⟩
    · left; linarith
    by_cases je : j = w + 1
    · right; exact ⟨by rw [je, hu], even, by omega⟩
    have := mono (show w + 1 < j by omega)
    left; linarith

/-- Half of one least positive subnormal. -/
noncomputable def unit : ℝ := (2 ^ 1075 : ℝ)⁻¹
theorem unit_pos : 0 < unit := by unfold unit; positivity

noncomputable def decode (w : ℕ) : ℝ := (coord w : ℝ) * (2 * unit)

def left (w : ℕ) : ℤ :=
  if w < 2 ^ 63 then lower (mag w) else -(cut (mag w) : ℤ)
def right (w : ℕ) : ℤ :=
  if w < 2 ^ 63 then cut (mag w) else -(lower (mag w) : ℤ)

/-- Exact zero belongs to positive zero. A negative value can round to negative zero. -/
def ownsRight (w : ℕ) := mag w % 2 = 0 ∧ (w < 2 ^ 63 ∨ mag w ≠ 0)

def rounds (v : ℝ) (w : ℕ) : Prop :=
  finite w ∧ (w < 2 ^ 63 ↔ 0 ≤ v) ∧ nearest unit |v| (mag w)

theorem signed_cell {w : ℕ} (hw : finite w) {v : ℝ}
    (ok : v ∈ Rounding.cell (left w * unit) (right w * unit)
      (mag w % 2 = 0) (ownsRight w)) : rounds v w := by
  have hp := unit_pos
  have hn : 0 ≤ (lower (mag w) : ℝ) * unit := by positivity
  refine ⟨hw, ?_⟩
  by_cases sign : w < 2 ^ 63
  · simp only [left, right, sign, ↓reduceIte, Int.cast_natCast, ownsRight,
      true_or, and_true] at ok
    have hv : 0 ≤ v := hn.trans (ok.1.elim le_of_lt fun e ↦ e.1.le)
    rw [abs_of_nonneg hv]
    exact ⟨iff_of_true sign hv, cell_nearest hp ok⟩
  simp only [left, right, sign, ↓reduceIte, Int.cast_neg, Int.cast_natCast,
    neg_mul, ownsRight, false_or] at ok
  have hv : v < 0 := by
    rcases ok.2 with lt | ⟨eq, _, nz⟩
    · linarith
    have pos : 0 < lower (mag w) := by
      rw [lower, ite_eq_right nz, cut]
      positivity
    have : 0 < (lower (mag w) : ℝ) * unit := by positivity
    linarith
  rw [abs_of_neg hv]
  refine ⟨iff_of_false sign hv.not_ge, cell_nearest hp ⟨?_, ?_⟩⟩
  · rcases ok.2 with lt | ⟨eq, even, _⟩
    · left; linarith
    exact Or.inr ⟨by linarith, even⟩
  · rcases ok.1 with lt | ⟨eq, even⟩
    · left; linarith
    exact Or.inr ⟨by linarith, even⟩

end UnivariateML.Generic.Binary64
