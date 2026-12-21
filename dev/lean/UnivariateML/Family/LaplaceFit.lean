module

public import UnivariateML.Family.Laplace
public import UnivariateML.Generic.ScalarFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binary64 Laplace scale with fixed location

## Deviations
The model sums unsigned grid distances in the fixed-width accumulator.
The native pilot instead splits signed contributions before cancellation.
Scaling and midpoint comparisons use mathematical integers. This result
does not cover compiled C++ or estimation of a free location.
-/

@[expose] public section

namespace UnivariateML.Laplace.WordFit

open Generic.Binary64 Generic.ExactAccumulator Generic.ScalarFit

variable {n : ℕ}

def Valid (d : Fin n → ℕ) (c : ℕ) : Prop :=
  0 < n ∧ n < 2 ^ 64 ∧ (∀ i, finite (d i)) ∧ finite c

instance (d : Fin n → ℕ) (c : ℕ) : Decidable (Valid d c) := by
  unfold Valid finite
  infer_instance

def distance (d : Fin n → ℕ) (c : ℕ) : ℕ :=
  total fun i ↦ (coord (d i) - coord c).natAbs

/-- A zero distance sum means no finite maximizing scale. -/
def fit (d : Fin n → ℕ) (c : ℕ) : Result :=
  if Valid d c then
    let a := distance d c
    if a = 0 then .unbounded else ratio (2 * a) n
  else .invalid

def Correct (d : Fin n → ℕ) (c : ℕ) (r : Result) : Prop :=
  let x := decode ∘ d
  let μ := decode c
  let b := meanAbsDev x μ
  let peak := {t ∈ Set.Ioi 0 | IsMaxOn (logLik x μ) (Set.Ioi 0) t} = {b}
  match r with
  | .invalid => ¬ Valid d c
  | .multiple => False
  | .unbounded => Valid d c ∧ (∀ i, x i = μ) ∧ ¬ BddAbove (logLik x μ '' Set.Ioi 0)
  | .overflow => Valid d c ∧ peak ∧ (cut (stop - 1) : ℝ) * unit ≤ b
  | .certified w ok => Valid d c ∧ peak ∧ rounds b w ∧ (ok = true ↔ 0 < decode w)

set_option exponentiation.threshold 5000 in
theorem distance_exact {d : Fin n → ℕ} {c : ℕ} (hd : Valid d c) :
    distance d c = ∑ i, (coord (d i) - coord c).natAbs := by
  apply total_exact hd.2.1
  intro i
  calc
    _ ≤ (coord (d i)).natAbs + (coord c).natAbs := Int.natAbs_sub_le _ _
    _ ≤ 2 ^ 2098 + 2 ^ 2098 :=
      Nat.add_le_add (coord_bound (hd.2.2.1 i)).le (coord_bound hd.2.2.2).le
    _ ≤ 2 ^ 4196 := by
      rw [← Nat.mul_two, ← pow_succ]
      exact Nat.pow_le_pow_right (by decide) (by decide)

/-- The exact scale times the sample size in units of half a least subnormal. -/
theorem scale_eq {d : Fin n → ℕ} {c : ℕ} (hd : Valid d c) :
    meanAbsDev (decode ∘ d) (decode c) * n = ((2 * distance d c : ℕ) : ℝ) * unit := by
  have hn : (0 : ℝ) < n := by exact_mod_cast hd.1
  have hu := unit_pos
  rw [meanAbsDev, div_mul_cancel₀ _ hn.ne', Nat.cast_mul, distance_exact hd,
    Nat.cast_sum, Finset.mul_sum, Finset.sum_mul]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [Function.comp_apply, decode, decode, ← sub_mul, abs_mul,
    abs_of_pos (show 0 < 2 * unit by positivity), Nat.cast_natAbs,
    Int.cast_abs, Int.cast_sub, Nat.cast_ofNat]
  ring

attribute [local irreducible] Generic.ScalarFit.search Generic.ScalarFit.ratio

/-- For every input, the fixed-location scale fit either rejects the input,
detects unboundedness, detects overflow or rounds the unique global MLE. -/
theorem fit_correct (d : Fin n → ℕ) (c : ℕ) : Correct d c (fit d c) := by
  unfold fit
  split
  · rename_i hd
    have he := scale_eq hd
    have hn : (0 : ℝ) < n := by exact_mod_cast hd.1
    dsimp only
    split
    · rename_i hz
      have zero : meanAbsDev (decode ∘ d) (decode c) = 0 := by
        rw [hz, mul_zero, Nat.cast_zero, zero_mul] at he
        exact (mul_eq_zero.mp he).resolve_right hn.ne'
      refine ⟨hd, (meanAbsDev_zero_iff hd.1 _ _).mp zero, ?_⟩
      rintro ⟨M, hM⟩
      obtain ⟨b, hb, hlt⟩ := heldLocation_unbounded hd.1 zero M
      exact hlt.not_ge (hM ⟨b, hb, rfl⟩)
    · rename_i hz
      have hp : 0 < meanAbsDev (decode ∘ d) (decode c) := by
        have hu := unit_pos
        have hpos : 0 < distance d c := Nat.pos_of_ne_zero hz
        apply pos_of_mul_pos_left _ hn.le
        rw [he]
        positivity
      have peak := heldLocation hd.1 hp
      have h := ratio_correct (a := 2 * distance d c) hd.1 hp.le he false
      generalize ratio (2 * distance d c) n false = r at h ⊢
      cases r with
      | invalid | multiple | unbounded => exact False.elim h
      | overflow => exact ⟨hd, peak, by simpa only [Rounded, abs_of_pos hp] using h⟩
      | certified w ok => exact ⟨hd, peak, h.1, by simpa using h.2⟩
  · rename_i bad
    exact bad

end UnivariateML.Laplace.WordFit
