module

public import UnivariateML.Generic.Binary64
public import UnivariateML.Generic.FixedMagnitude
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Native word operations for exact binary64 comparisons

Executable counterparts of `exact64.hpp` field extraction and midpoint construction,
and one limb of `fixed_uint.hpp` addition and subtraction.

## Deviations
The input is already a word. Lean's UInt64 and UInt32 model the unsigned operations,
including wraparound. No claim is made about C++ compilation, memory representation,
or loop execution. Field identities hold for all bit patterns. Only finite magnitudes
are interpreted as lower endpoints of rounding cells.
-/

@[expose] public section

namespace UnivariateML.Generic.NativeWord

open Binary64 (mag exponent mantissa shift cut grid)

def exponentBits (w : UInt64) : UInt32 := ((w >>> 52) &&& 2047).toUInt32

def fraction (w : UInt64) : UInt64 := w &&& (((1 : UInt64) <<< 52) - 1)

def unpack (w : UInt64) : UInt64 × UInt32 :=
  let e := exponentBits w
  (fraction w + (if e = 0 then (0 : UInt64) else (1 : UInt64) <<< 52), if e = 0 then 0 else e - 1)

theorem exponentBits_eq (w : UInt64) : (exponentBits w).toNat = exponent (mag w.toNat) := by
  rw [exponentBits, UInt64.toNat_toUInt32, UInt64.toNat_and, UInt64.toNat_shiftRight]
  change (w.toNat >>> 52 &&& 2047) % 2 ^ 32 = _
  rw [← (Binary64.unpack w.toNat).1, (Binary64.fields w.toNat).1]
  omega

theorem fraction_eq (w : UInt64) : (fraction w).toNat = mag w.toNat % 2 ^ 52 := by
  rw [fraction, UInt64.toNat_and]
  exact (Binary64.unpack w.toNat).2.1.symm

theorem unpack_eq (w : UInt64) :
    (unpack w).1.toNat = mantissa (mag w.toNat) ∧ (unpack w).2.toNat = shift (mag w.toNat) := by
  have he := exponentBits_eq w
  simp only [unpack, UInt64.toNat_add, fraction_eq, mantissa, shift, ← he]
  by_cases h : exponentBits w = 0
  · simp [h]
    omega
  have hn : (exponentBits w).toNat ≠ 0 := fun h' => h (UInt32.toNat_inj.mp h')
  have hp : 1 ≤ exponentBits w := UInt32.le_iff_toNat_le.mpr (by change 1 ≤ _; omega)
  simp only [h, hn, ↓reduceIte, UInt32.toNat_sub_of_le _ _ hp]
  rw [show ((1 : UInt64) <<< 52).toNat = 2 ^ 52 by decide, show (1 : UInt32).toNat = 1 by decide]
  omega

def cutCoefficient (w : UInt64) : UInt64 := 2 * (unpack w).1 + 1

theorem cut_eq (w : UInt64) :
    (cutCoefficient w).toNat * 2 ^ (unpack w).2.toNat = cut (mag w.toNat) := by
  rw [cutCoefficient, UInt64.toNat_add, UInt64.toNat_mul, (unpack_eq w).1, (unpack_eq w).2, cut]
  congr 1
  change (2 * mantissa _ % 2 ^ 64 + 1) % 2 ^ 64 = _
  unfold mantissa
  split <;> omega

theorem midpoint (w : UInt64) (hw : w.toNat < Binary64.stop) :
    (cutCoefficient w).toNat * 2 ^ (unpack w).2.toNat = grid w.toNat + grid (w.toNat + 1) := by
  rw [cut_eq, mag, Nat.mod_eq_of_lt (by unfold Binary64.stop at hw; omega), Binary64.midpoint]

theorem tie_bit (w : UInt64) : (w &&& 1).toNat = mantissa (mag w.toNat) % 2 := by
  rw [UInt64.toNat_and, Binary64.parity]
  exact (Binary64.unpack w.toNat).2.2.symm

open FixedMagnitude (base carry borrow subWord)

def addStep (x v : UInt64) : UInt64 × UInt64 :=
  let sum := x + v
  (sum, if sum < x then 1 else 0)

def subStep (x y c : UInt64) : UInt64 × UInt64 :=
  let first := x - y
  (first - c, if x < y ∨ first < c then 1 else 0)

theorem addStep_eq (x v : UInt64) :
    (addStep x v).1.toNat = (x.toNat + v.toNat) % base ∧
    (addStep x v).2.toNat = carry x.toNat v.toNat := by
  simp only [addStep, UInt64.lt_iff_toNat_lt, UInt64.toNat_add, carry, base]
  split <;> exact ⟨trivial, rfl⟩

private theorem sub_eq (x y : UInt64) : (x - y).toNat = subWord x.toNat y.toNat := by
  rw [UInt64.toNat_sub, subWord, base]
  have := y.toNat_lt
  omega

theorem subStep_eq (x y c : UInt64) :
    (subStep x y c).1.toNat = subWord (subWord x.toNat y.toNat) c.toNat ∧
    (subStep x y c).2.toNat = borrow x.toNat y.toNat c.toNat := by
  simp only [subStep, UInt64.lt_iff_toNat_lt, sub_eq, borrow]
  split <;> exact ⟨trivial, rfl⟩

theorem addStep_exact (x v : UInt64) :
    (addStep x v).1.toNat + base * (addStep x v).2.toNat = x.toNat + v.toNat := by
  rw [(addStep_eq x v).1, (addStep_eq x v).2,
    FixedMagnitude.carry_eq x.toNat_lt v.toNat_lt, Nat.mod_add_div]

theorem subStep_exact (x y c : UInt64) (hc : c.toNat ≤ 1) :
    (subStep x y c).1.toNat + y.toNat + c.toNat =
      x.toNat + base * (subStep x y c).2.toNat := by
  rw [(subStep_eq x y c).1, (subStep_eq x y c).2]
  exact FixedMagnitude.subWord_exact x.toNat_lt y.toNat_lt hc

end UnivariateML.Generic.NativeWord
