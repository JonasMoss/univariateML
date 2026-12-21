module

public import UnivariateML.Generic.ScalarFit
public import UnivariateML.Family.ClosedForm
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Root mean square about a fixed binary64 center

## Deviations
Inputs are word indices, including a fixed parameter. Squared distances
use exact natural arithmetic. The caller checks finite inputs and support.
This does not verify compiled C++ or its environment checks.
-/

@[expose] public section

namespace UnivariateML.Normal.HeldFit

open Generic.Binary64 Generic.ScalarFit

variable {n : ℕ}

/-- Sum of squared grid distances before multiplying by the grid spacing squared. -/
def dist2 (d : Fin n → ℕ) (c : ℕ) : ℕ :=
  ∑ i, (coord (d i) - coord c).natAbs ^ 2

theorem dist2_zero (d : Fin n → ℕ) (c : ℕ) :
    dist2 d c = 0 ↔ ∀ i, decode (d i) = decode c := by
  have hu := unit_pos
  have hp : 2 * unit ≠ 0 := by positivity
  rw [dist2, Finset.sum_eq_zero_iff_of_nonneg (fun _ _ ↦ Nat.zero_le _)]
  simp [decode, mul_left_inj' hp, sub_eq_zero]

theorem rms_eq (hn : 0 < n) (d : Fin n → ℕ) (c : ℕ) :
    sd (decode ∘ d) (decode c) ^ 2 * (n : ℝ) = ((4 * dist2 d c : ℕ) : ℝ) * unit ^ 2 := by
  have hp : (0 : ℝ) < n := by exact_mod_cast hn
  have hr : 0 ≤ residual (decode ∘ d) (decode c) := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  rw [sd, Real.sq_sqrt (div_nonneg hr hp.le), div_mul_cancel₀ _ hp.ne', residual,
    Nat.cast_mul, dist2, Nat.cast_sum, Finset.mul_sum, Finset.sum_mul]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [Function.comp_apply, decode, decode, Nat.cast_pow, Nat.cast_natAbs, Int.cast_abs,
    sq_abs, Int.cast_sub, Nat.cast_ofNat]
  ring

theorem coord_pos (w : ℕ) : 0 < coord w ↔ 0 < decode w := by
  have hu := unit_pos
  rw [decode, mul_pos_iff_of_pos_right (show 0 < 2 * unit by positivity)]
  exact_mod_cast Iff.rfl

/-- Zero residual signals an unbounded likelihood, unlike a positive RMS
that rounds to zero. -/
def rms (d : Fin n → ℕ) (c : ℕ) : Result :=
  if dist2 d c = 0 then .unbounded else root (4 * dist2 d c) n

def RmsCorrect (d : Fin n → ℕ) (c : ℕ) (r : Result) : Prop :=
  match r with
  | .invalid | .multiple => False
  | .unbounded => ∀ i, decode (d i) = decode c
  | .overflow => (cut (stop - 1) : ℝ) * unit ≤ sd (decode ∘ d) (decode c) ∧
      ∃ i, decode (d i) ≠ decode c
  | .certified w ok => (∃ i, decode (d i) ≠ decode c) ∧
      rounds (sd (decode ∘ d) (decode c)) w ∧ (ok = true ↔ 0 < decode w)

attribute [local irreducible] Generic.ScalarFit.search Generic.ScalarFit.root

theorem rms_correct (hn : 0 < n) (d : Fin n → ℕ) (c : ℕ) :
    RmsCorrect d c (rms d c) := by
  unfold rms
  split
  · rename_i hz
    exact (dist2_zero d c).mp hz
  rename_i hz
  have hx := mt (dist2_zero d c).mpr hz
  push Not at hx
  have hv : 0 ≤ sd (decode ∘ d) (decode c) := Real.sqrt_nonneg _
  have h : Rounded (sd (decode ∘ d) (decode c)) false (root (4 * dist2 d c) n) := by
    exact root_correct (a := 4 * dist2 d c) (d := n) hn hv (rms_eq hn d c)
  generalize root (4 * dist2 d c) n = r at h ⊢
  cases r with
  | invalid | multiple | unbounded => exact False.elim h
  | overflow => exact ⟨by simpa only [Rounded, abs_of_nonneg hv] using h, hx⟩
  | certified w ok => exact ⟨hx, h.1, by simpa using h.2⟩

end UnivariateML.Normal.HeldFit
