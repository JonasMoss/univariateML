module

public import UnivariateML.Family.Discrete2
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact Yule–Simon shape certificates

At a binary64 midpoint the log-shape score is rational. Its strict
decrease compares the unique maximizer to the midpoint, including equality.

## Deviations

The theorem takes natural counts without a size cap. Replay sums the
finite products directly and is intended for modest counts.
-/

@[expose] public section
namespace UnivariateML.YuleSimon.Check
open Set Real Generic.Binary64
open Weibull.Check (lowerCut upperCut)

variable {n w : ℕ} {xs : Fin n → ℕ}

def score (xs : Fin n → ℕ) (c : ℚ) : ℚ :=
  ∑ i, (1 - ∑ j ∈ Finset.range (xs i), c / (c + ((j : ℚ) + 1)))

def Accept (xs : Fin n → ℕ) (w : ℕ) :=
  0 < n ∧ (∀ i, 0 < xs i) ∧ (∃ i, 1 < xs i) ∧ finite w ∧
  0 < lowerCut w ∧ 0 < upperCut w ∧
  (0 < score xs (lowerCut w) ∨ score xs (lowerCut w) = 0 ∧ mag w % 2 = 0) ∧
  (score xs (upperCut w) < 0 ∨ score xs (upperCut w) = 0 ∧ ownsRight w)

instance (xs : Fin n → ℕ) (w : ℕ) : Decidable (Accept xs w) := by
  unfold Accept finite ownsRight
  infer_instance

private theorem anti (hn : 0 < n) (hx : ∀ i, 0 < xs i) :
    StrictAntiOn (fun t ↦ logShapeScore xs (log t)) (Ioi 0) := by
  intro s hs t ht h
  change 0 < s at hs
  change 0 < t at ht
  simp only [logShapeScore, exp_log hs, exp_log ht]
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  apply Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
  intro i _
  apply sub_lt_sub_left
  apply Finset.sum_lt_sum_of_nonempty ⟨0, Finset.mem_range.mpr (hx i)⟩
  intro j _
  apply (div_lt_div_iff₀ (by positivity) (by positivity)).mpr
  nlinarith [mul_pos (sub_pos.mpr h) (show 0 < (j : ℝ) + 1 by positivity)]

private theorem cast_score {c : ℚ} (hc : 0 < c) :
    (score xs c : ℝ) = logShapeScore xs (log c) := by
  simp [score, logShapeScore, exp_log (Rat.cast_pos.mpr hc)]

theorem Accept.correct (h : Accept xs w) :
    ∃ t, rounds t w ∧ ∀ u, u ∈ Ioi 0 ∧ IsMaxOn (logLik xs) (Ioi 0) u ↔ u = t := by
  obtain ⟨hn, hx, big, fw, hl, hr, lo, hi⟩ := h
  obtain ⟨⟨t, ⟨ht, zero⟩, uniq⟩, best⟩ := mle hn hx big
  have ha := anti hn hx
  have lt : (lowerCut w : ℝ) ∈ Ioi 0 := Rat.cast_pos.mpr hl
  have rt : (upperCut w : ℝ) ∈ Ioi 0 := Rat.cast_pos.mpr hr
  refine ⟨t, signed_cell fw ?_, fun u ↦ ⟨fun hu ↦ uniq u ⟨hu.1, (best u hu.1).mp hu.2⟩,
    by rintro rfl; exact ⟨ht, (best _ ht).mpr zero⟩⟩⟩
  have left_eq : left w * unit = (lowerCut w : ℝ) := by simp [lowerCut, unit]
  have right_eq : right w * unit = (upperCut w : ℝ) := by simp [upperCut, unit]
  rw [left_eq, right_eq]
  constructor
  · rcases lo with pos | ⟨eq, even⟩
    · left
      apply (ha.lt_iff_gt ht lt).mp
      simpa [zero, ← cast_score hl] using (Rat.cast_pos (K := ℝ) |>.mpr pos)
    · exact Or.inr ⟨uniq _ ⟨lt, by rw [← cast_score hl, eq, Rat.cast_zero]⟩, even⟩
  · rcases hi with neg | ⟨eq, even⟩
    · left
      apply (ha.lt_iff_gt rt ht).mp
      simpa [zero, ← cast_score hr] using (Rat.cast_lt_zero (K := ℝ) |>.mpr neg)
    · exact Or.inr ⟨(uniq _ ⟨rt, by rw [← cast_score hr, eq, Rat.cast_zero]⟩).symm, even⟩

abbrev Boundary (xs : Fin n → ℕ) := 0 < n ∧ ∀ i, xs i = 1

theorem Boundary.unattained (h : Boundary xs) :
    sSup (logLik xs '' Ioi 0) = 0 ∧
    ¬ ∃ t ∈ Ioi 0, IsMaxOn (logLik xs) (Ioi 0) t :=
  (allOnes_boundary h.1 h.2).2

end UnivariateML.YuleSimon.Check
