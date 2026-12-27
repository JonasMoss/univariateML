module

public import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shifting a gamma ratio by an integer

Apply the gamma recurrence to both arguments and collect all rising
factors in a single rational number before evaluating its logarithm.

## Deviations

Both arguments must be positive rationals. The shift can be zero.
-/

@[expose] public section
namespace UnivariateML.GammaRatioShift

open Real

def factor (x y : ℚ) (k : ℕ) : ℚ :=
  (∏ i ∈ Finset.range k, (x + i)) / (∏ i ∈ Finset.range k, (y + i))

private theorem recurrence {x : ℝ} (hx : 0 < x) (k : ℕ) :
    Gamma (x + k) = Gamma x * ∏ i ∈ Finset.range k, (x + i) := by
  induction k with
  | zero => simp
  | succ k ih =>
    rw [Nat.cast_succ, ← add_assoc, Gamma_add_one (by positivity : x + k ≠ 0),
      ih, Finset.prod_range_succ]
    ring

theorem shift {x y : ℚ} (hx : 0 < x) (hy : 0 < y) (k : ℕ) :
    log (Gamma y / Gamma x) = log (Gamma ((y : ℝ) + k)) - log (Gamma ((x : ℝ) + k)) +
      log (factor x y k) := by
  have hx' : 0 < (x : ℝ) := Rat.cast_pos.mpr hx
  have hy' : 0 < (y : ℝ) := Rat.cast_pos.mpr hy
  have px : (0 : ℝ) < ∏ i ∈ Finset.range k, ((x : ℝ) + i) :=
    Finset.prod_pos fun i _ ↦ by positivity
  have py : (0 : ℝ) < ∏ i ∈ Finset.range k, ((y : ℝ) + i) :=
    Finset.prod_pos fun i _ ↦ by positivity
  have gx := (Gamma_pos_of_pos hx').ne'
  have gy := (Gamma_pos_of_pos hy').ne'
  unfold factor
  push_cast
  rw [recurrence hy', recurrence hx', log_mul gy py.ne', log_mul gx px.ne',
    log_div gy gx, log_div px.ne' py.ne']
  ring

end UnivariateML.GammaRatioShift
