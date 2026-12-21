module

public import UnivariateML.Generic.Binary64Search
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact nonnegative ratio and root searches

## Deviations
The search compares mathematical integers. The caller establishes the
scaling identity and the statistical interpretation of each result.
For these nonnegative targets, the domain flag tests positivity unless
zero is permitted. No assumption about a compiled implementation is made.
-/

@[expose] public section

namespace UnivariateML.Generic.ScalarFit

open Binary64

inductive Result where
  | invalid
  | unbounded
  | multiple
  | overflow
  | certified (word : ℕ) (inDomain : Bool)
  deriving Repr, DecidableEq

def Rounded (v : ℝ) (allowZero : Bool) (r : Result) : Prop :=
  match r with
  | .overflow => (cut (stop - 1) : ℝ) * unit ≤ |v|
  | .certified w ok => rounds v w ∧ (ok = true ↔ allowZero = true ∨ 0 < decode w)
  | _ => False

theorem positive_word {v : ℝ} {w : ℕ} (hv : 0 ≤ v) (hr : rounds v w) :
    w ≠ 0 ↔ 0 < decode w := by
  have hs := hr.2.1.mpr hv
  have hp := unit_pos
  rw [decode, coord, ite_eq_left hs, mag, Nat.mod_eq_of_lt hs, Int.cast_natCast]
  constructor
  · intro hz
    have hgrid : 0 < grid w := (Nat.zero_le _).trans_lt (grid_strict (Nat.pos_of_ne_zero hz))
    positivity
  · intro h hz
    subst w
    rw [show grid 0 = 0 by decide, Nat.cast_zero, zero_mul] at h
    exact lt_irrefl _ h

theorem scaled_cmp {v h : ℝ} {a d : ℕ} (hh : 0 < h) (hd : 0 < d)
    (eq : v * d = a * h) (k : ℕ) :
    (compare a (d * k) = .gt ↔ (k : ℝ) * h < v) ∧
    (compare a (d * k) = .eq ↔ (k : ℝ) * h = v) := by
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  rw [Nat.compare_eq_gt, compare_eq_iff_eq, eq_comm (a := a),
    ← mul_lt_mul_iff_left₀ hd', ← mul_left_inj' hd'.ne', eq,
    mul_right_comm (k : ℝ) h, mul_lt_mul_iff_left₀ hh, mul_left_inj' hh.ne',
    mul_comm d k]
  exact_mod_cast And.intro Iff.rfl Iff.rfl

def search (cmp : ℕ → Ordering) (allowZero : Bool) : Result :=
  match Search.result cmp false with
  | none => .overflow
  | some w => .certified w (allowZero || decide (w ≠ 0))

theorem search_correct {v : ℝ} (hv : 0 ≤ v) {cmp : ℕ → Ordering}
    (hc : Search.ExactCmp cmp v) (allowZero : Bool) :
    Rounded v allowZero (search cmp allowZero) := by
  unfold search
  cases hr : Search.result cmp false with
  | none => exact (Search.overflow_iff hc false).mp hr
  | some w =>
    have hw := Search.result_rounds hc (iff_of_false Bool.false_ne_true hv.not_gt) hr
    exact ⟨hw, by simp only [Bool.or_eq_true, decide_eq_true_iff, positive_word hv hw]⟩

def ratio (a d : ℕ) (allowZero : Bool := false) : Result :=
  search (fun k ↦ compare a (d * k)) allowZero

def root (a d : ℕ) : Result :=
  search (fun k ↦ compare a (d * k ^ 2)) false

attribute [local irreducible] search Rounded

theorem ratio_correct {a d : ℕ} {v : ℝ} (hd : 0 < d) (hv : 0 ≤ v)
    (he : v * d = a * unit) (allowZero : Bool := false) :
    Rounded v allowZero (ratio a d allowZero) := by
  unfold ratio
  refine search_correct hv (cmp := fun k ↦ compare a (d * k)) ?_ allowZero
  intro w _
  rw [abs_of_nonneg hv]
  exact scaled_cmp unit_pos hd he (cut w)

theorem root_correct {a d : ℕ} {v : ℝ} (hd : 0 < d) (hv : 0 ≤ v)
    (he : v ^ 2 * d = a * unit ^ 2) : Rounded v false (root a d) := by
  unfold root
  refine search_correct hv (cmp := fun k ↦ compare a (d * k ^ 2)) ?_ false
  intro w _
  have e := scaled_cmp (pow_pos unit_pos 2) hd he (cut w ^ 2)
  have hc := mul_nonneg (Nat.cast_nonneg (α := ℝ) (cut w)) unit_pos.le
  rw [Nat.cast_pow, ← mul_pow (cut w : ℝ) unit, sq_lt_sq₀ hc hv, sq_eq_sq₀ hc hv] at e
  rw [abs_of_nonneg hv]
  exact e

end UnivariateML.Generic.ScalarFit
