module

public import UnivariateML.Family.NormalCompare
public import UnivariateML.Family.NormalSigns
public import UnivariateML.Family.NormalOutcome
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint normal fit from sample words

## Deviations
The executable model decodes natural-number words, accumulates exact grid
moments and encodes the comparison operands as 72-word magnitudes.
The zero-variance test uses natural arithmetic. This proves the model's
outcome contract, without assumptions on proposed answers or comparison
signs. Object representation and compiled C++ execution are outside it.
-/

@[expose] public section

namespace UnivariateML.Normal.WordFit

open Generic.Binary64 Generic.ExactAccumulator

variable {n : ℕ}

/-- Compute the answer using only the observations. -/
def fit (d : Fin n → ℕ) : Outcome :=
  if ValidInput d then
    let z := coord ∘ d
    let sum := signed z
    let s := sum.natAbs
    let q := (squares z).toNat
    if n * q - s ^ 2 = 0 then .unbounded
    else solve (meanCmp n s) (sdCmp n s q) (decide (sum < 0))
  else .invalid

/-- The fixed-width implementation agrees with both scalar cut predicates. -/
theorem exact_comparators {d : Fin n → ℕ} (hd : ValidInput d) :
    let z := coord ∘ d
    let s := (signed z).natAbs
    let q := (squares z).toNat
    let x := decode ∘ d
    Search.ExactCmp (meanCmp n s) (mean x) ∧
    Search.ExactCmp (sdCmp n s q) (sd x (mean x)) := by
  intro z s q x
  obtain ⟨hm, hs, _⟩ := signs hd.1 hd.2.1 d hd.2.2
  constructor
  · intro w hw
    rw [(comparisons hd.2.1 d hd.2.2 hw).1]
    exact hm w hw
  · intro w hw
    rw [(comparisons hd.2.1 d hd.2.2 hw).2]
    exact hs w hw

/-- Invalid inputs, constant samples and correctly rounded unique global
maxima exhaust the outcomes for this model. -/
theorem fit_correct (d : Fin n → ℕ) : Correct d (fit d) := by
  unfold fit
  split
  · rename_i hd
    obtain ⟨_, _, sign, zero⟩ := signs hd.1 hd.2.1 d hd.2.2
    dsimp only
    split
    · rename_i h
      have hc := zero.mp h
      exact ⟨hd, hc, constant_unbounded hd.1 fun ⟨i, j, ne⟩ ↦ ne (hc i j)⟩
    · rename_i h
      have hx := mt zero.mpr h
      push Not at hx
      obtain ⟨hm, hs⟩ := exact_comparators hd
      exact solve_correct hd hx hm hs (decide_eq_true_iff.trans sign)
  · rename_i h
    exact h

end UnivariateML.Normal.WordFit
