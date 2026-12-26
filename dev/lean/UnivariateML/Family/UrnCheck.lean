module

public import UnivariateML.Family.Hypergeometric
public import UnivariateML.Family.Discrete4NHyper
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact maximizing sets for a fixed population

The second coordinate is draws for the ordinary urn and the stopping
count for the negative urn. Observations in the latter are total draws.

## Deviations

The checker compares all positive-likelihood candidates at a supplied
population. It does not certify population-tail bounds or infeasibility.
-/

@[expose] public section
namespace UnivariateML.Urn.Check
open Set

abbrev Point := ℕ × ℕ
variable {h : ℕ}

def mass (negative : Bool) (N m k x : ℕ) : ℚ :=
  if negative then
    if m ≤ N ∧ k ≤ m ∧ (if k = 0 then x = 0 else k ≤ x ∧ x-k ≤ N-m) then
      ((k+(x-k)-1).choose (k-1) : ℚ) *
        ((m.descFactorial k : ℚ) * (N-m).descFactorial (x-k) /
          ((m+(N-m)).descFactorial (k+(x-k)) : ℚ))
    else 0
  else
    if m ≤ N ∧ k ≤ N ∧ x ≤ m ∧ x ≤ k ∧ m+k ≤ N+x then
      (m.choose x : ℚ) * (N-m).choose (k-x) / N.choose k
    else 0

def score (negative : Bool) (N : ℕ) (xs : Fin h → ℕ) (p : Point) :=
  ∏ i, mass negative N p.1 p.2 (xs i)

noncomputable def likelihood (negative : Bool) (N : ℕ) (xs : Fin h → ℕ) (p : Point) :=
  if negative then Discrete4NHyper.totalLikelihood xs N p.1 p.2
  else Hypergeometric.likelihood p.1 N p.2 xs

theorem cast_score (negative : Bool) (N : ℕ) (xs : Fin h → ℕ) (p : Point) :
    (score negative N xs p : ℝ) = likelihood negative N xs p := by
  unfold score likelihood
  rw [Rat.cast_prod]
  cases negative
  · simp only [Bool.false_eq_true, ↓reduceIte, Hypergeometric.likelihood]
    apply Finset.prod_congr rfl
    intro i _
    by_cases hc : Hypergeometric.Compatible p.1 N p.2 (xs i)
    · rw [Hypergeometric.mass_choose hc]
      unfold Hypergeometric.Compatible at hc
      simp [mass, hc]
    · rw [Hypergeometric.mass, ite_eq_right hc]
      unfold Hypergeometric.Compatible at hc
      simp [mass, hc]
  · simp only [↓reduceIte, Discrete4NHyper.totalLikelihood]
    apply Finset.prod_congr rfl
    intro i _
    simp [mass, Discrete4NHyper.totalMass, Discrete4NHyper.Compatible,
      NegHypergeometric.mass, NegHypergeometric.reducedMass]
    split_ifs <;> simp_all

def allowed (N : ℕ) (m k : Option ℕ) (p : Point) :=
  p.1 ≤ N ∧ p.2 ≤ N ∧ m.getD p.1 = p.1 ∧ k.getD p.2 = p.2

instance (N : ℕ) (m k : Option ℕ) (p : Point) : Decidable (allowed N m k p) := by
  unfold allowed
  infer_instance

def Accept (negative : Bool) (N : ℕ) (m k : Option ℕ) (xs : Fin h → ℕ)
    (a : Point) (ps : List Point) :=
  0 < h ∧ allowed N m k a ∧ 0 < score negative N xs a ∧
  (∀ p ∈ ps, allowed N m k p) ∧
  ∀ i j : Fin (N + 1), let p := (i.val, j.val)
    allowed N m k p → score negative N xs p ≤ score negative N xs a ∧
      (p ∈ ps ↔ score negative N xs p = score negative N xs a)

instance (negative : Bool) (N : ℕ) (m k : Option ℕ) (xs : Fin h → ℕ)
    (a : Point) (ps : List Point) : Decidable (Accept negative N m k xs a ps) := by
  unfold Accept
  infer_instance

theorem Accept.correct {negative : Bool} {N : ℕ} {m k : Option ℕ} {xs : Fin h → ℕ}
    {a : Point} {ps : List Point} (ok : Accept negative N m k xs a ps) :
    a ∈ ps ∧ 0 < likelihood negative N xs a ∧
    ∀ p, p ∈ ps ↔ allowed N m k p ∧ IsMaxOn (likelihood negative N xs) {q | allowed N m k q} p := by
  obtain ⟨_, ha, hp, valid, check⟩ := ok
  have test (p : Point) (h : allowed N m k p) :
      likelihood negative N xs p ≤ likelihood negative N xs a ∧
      (p ∈ ps ↔ likelihood negative N xs p = likelihood negative N xs a) := by
    simp only [← cast_score, Rat.cast_le, Rat.cast_inj]
    exact check ⟨p.1, Nat.lt_succ_of_le h.1⟩ ⟨p.2, Nat.lt_succ_of_le h.2.1⟩ h
  refine ⟨(test a ha).2.mpr rfl, by rw [← cast_score]; exact Rat.cast_pos.mpr hp, ?_⟩
  intro p
  constructor
  · intro mem
    have h := valid p mem
    refine ⟨h, fun q hq ↦ (test q hq).1.trans_eq ((test p h).2.mp mem).symm⟩
  · rintro ⟨h, best⟩
    exact (test p h).2.mpr (le_antisymm (test p h).1 (best ha))

end UnivariateML.Urn.Check
