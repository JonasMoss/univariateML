module

public import UnivariateML.Generic.CT1RationalLog
public import UnivariateML.Generic.CT1FixedLog
public import Mathlib.Data.Rat.Floor

/-! Executable range reduction and outward rounding for the logarithms
in the finite covers. The checker itself uses only rational arithmetic. -/

@[expose] public section

namespace UnivariateML.CT1LogReplay

open Real Set

def series (x : ℚ) : ℚ × ℚ :=
  (CT1RationalLog.lower x 14, CT1RationalLog.upper x 14)

private theorem series_ok {x : ℚ} (hx : 1 ≤ x) :
    (↑(series x).1 : ℝ) ≤ log (x : ℝ) ∧ log (x : ℝ) ≤ (↑(series x).2 : ℝ) := by
  have h := CT1RationalLog.reduced_bounds (k := 0) hx
    (by simp : x = 2 ^ (0 : ℤ) * x) 14
  simpa [series] using h

/-- A prechecked log-two enclosure used for every range-reduction step. -/
def baseTwo : ℚ × ℚ := (0.6931471805598,0.6931471805601)

private theorem base_two_ok :
    (baseTwo.1 : ℝ) ≤ log (2 : ℝ) ∧ log (2 : ℝ) ≤ (baseTwo.2 : ℝ) := by
  have h := series_ok (show (1 : ℚ) ≤ 2 by norm_num)
  have hl : baseTwo.1 ≤ (series 2).1 := by
    norm_num [baseTwo,series,CT1RationalLog.lower,Finset.sum_range_succ]
  have hu : (series 2).2 ≤ baseTwo.2 := by
    norm_num [baseTwo,series,CT1RationalLog.upper,CT1RationalLog.lower,Finset.sum_range_succ]
  exact ⟨(by exact_mod_cast hl : (baseTwo.1 : ℝ) ≤ ((series 2).1 : ℝ)).trans
    (by simpa using h.1), (by simpa using h.2 :
    log (2 : ℝ) ≤ ((series 2).2 : ℝ)).trans (by exact_mod_cast hu)⟩

/-- Use the checked integer grid for reduced inputs and the rational
series outside the grid. -/
def base (x : ℚ) : ℚ × ℚ :=
  if x ≤ 2 then CT1FixedLog.bounds x else series x

private theorem base_ok {x : ℚ} (hx : 1 ≤ x) :
    (↑(base x).1 : ℝ) ≤ log (x : ℝ) ∧ log (x : ℝ) ≤ (↑(base x).2 : ℝ) := by
  by_cases h : x ≤ 2
  · simpa only [base,if_pos h] using CT1FixedLog.bounds_ok hx h
  · simpa only [base,if_neg h] using series_ok hx

def reduce : ℕ → ℚ → ℚ × ℚ
  | 0, x =>
      if x < 1 then (-(base x⁻¹).2, -(base x⁻¹).1) else base x
  | n+1, x =>
      if x < 1 then
        let b := reduce n (2*x)
        (b.1-baseTwo.2,b.2-baseTwo.1)
      else if 2 < x then
        let b := reduce n (x/2)
        (b.1+baseTwo.1,b.2+baseTwo.2)
      else base x

private theorem reduce_ok (n : ℕ) {x : ℚ} (hx : 0 < x) :
    ((reduce n x).1 : ℝ) ≤ log (x : ℝ) ∧ log (x : ℝ) ≤ ((reduce n x).2 : ℝ) := by
  induction n generalizing x with
  | zero =>
    rw [reduce]
    by_cases h : x < 1
    · rw [if_pos h]
      have hb := base_ok ((one_le_inv₀ hx).mpr h.le)
      push_cast at hb ⊢
      rw [log_inv] at hb
      exact ⟨by linarith only [hb.2],by linarith only [hb.1]⟩
    · rw [if_neg h]
      exact base_ok (le_of_not_gt h)
  | succ n ih =>
    have hx' : 0 < (x : ℝ) := by exact_mod_cast hx
    have h₂ := base_two_ok
    rw [reduce]
    by_cases h : x < 1
    · rw [if_pos h]
      have hb := ih (mul_pos (show (0 : ℚ) < 2 by norm_num) hx)
      simp only [Rat.cast_mul, Rat.cast_ofNat, log_mul two_ne_zero hx'.ne'] at hb
      push_cast
      exact ⟨by linarith only [hb.1,h₂.2],by linarith only [hb.2,h₂.1]⟩
    · rw [if_neg h]
      by_cases h' : 2 < x
      · rw [if_pos h']
        have hb := ih (div_pos hx (show (0 : ℚ) < 2 by norm_num))
        simp only [Rat.cast_div, Rat.cast_ofNat, log_div hx'.ne' two_ne_zero] at hb
        push_cast
        exact ⟨by linarith only [hb.1,h₂.1],by linarith only [hb.2,h₂.2]⟩
      · rw [if_neg h']
        exact base_ok (le_of_not_gt h)

def down (q : ℚ) : ℚ := (⌊q*10^14⌋ : ℚ)/10^14
def up (q : ℚ) : ℚ := -down (-q)

private theorem down_le (q : ℚ) : down q ≤ q :=
  (div_le_iff₀ (by norm_num)).2 (Int.floor_le _)

private theorem le_up (q : ℚ) : q ≤ up q := by
  unfold up
  linarith only [down_le (-q)]

/-- Lower log endpoint, with the exact value at zero in Lean's log convention. -/
def logLower (x : ℚ) : ℚ :=
  if x = 0 then 0 else down (reduce 64 x).1

/-- Upper log endpoint, with the exact value at zero in Lean's log convention. -/
def logUpper (x : ℚ) : ℚ :=
  if x = 0 then 0 else up (reduce 64 x).2

theorem logLower_le {x : ℚ} (hx : 0 ≤ x) : (logLower x : ℝ) ≤ log (x : ℝ) := by
  rcases hx.eq_or_lt with h | h
  · subst x
    simp [logLower]
  · rw [logLower, if_neg h.ne']
    exact (show (down (reduce 64 x).1 : ℝ) ≤ ((reduce 64 x).1 : ℝ) by
      exact_mod_cast down_le _).trans (reduce_ok 64 h).1

theorem le_logUpper {x : ℚ} (hx : 0 ≤ x) : log (x : ℝ) ≤ (logUpper x : ℝ) := by
  rcases hx.eq_or_lt with h | h
  · subst x
    simp [logUpper]
  · rw [logUpper, if_neg h.ne']
    exact (reduce_ok 64 h).2.trans (show ((reduce 64 x).2 : ℝ) ≤
      (up (reduce 64 x).2 : ℝ) by exact_mod_cast le_up _)

end UnivariateML.CT1LogReplay

end
