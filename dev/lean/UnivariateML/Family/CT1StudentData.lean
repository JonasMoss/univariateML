module

public import UnivariateML.Generic.CT1LogReplay
public import Mathlib.Data.Fin.VecNotation
public import Mathlib.Tactic.FinCases

set_option linter.style.longLine false
set_option linter.style.whitespace false
set_option linter.style.maxHeartbeats false

/-! Exact rational dual certificates for the twenty-observation sample.
Individual kernel checks keep the arithmetic certifying each leaf local. -/

@[expose] public section

namespace UnivariateML.CT1StudentData

open Finset

def observations : Fin 20 → ℕ :=
  ![0,20,29,40,47,48,59,59,59,60,61,61,62,67,82,84,89,94,141,152]

def ratSample (i : Fin 20) : ℚ := (observations i : ℚ)/152

def retained (l r : ℚ) (i : Fin 20) : ℚ :=
  if ratSample i < l then l-ratSample i else max (ratSample i-r) 0

def omega (q l : ℚ) (p : Fin 20 → ℚ) : ℚ :=
  ((q+1)/20)*∑ i, if ratSample i < l then p i else 0

def entropyLower (p : ℚ) : ℚ :=
  -p * CT1LogReplay.logUpper p-(1-p)*CT1LogReplay.logUpper (1-p)

def dualUpper (q l r C : ℚ) (p : Fin 20 → ℚ) : ℚ :=
  C - entropyLower (omega q l p) -
    (q+1)/40 * ∑ i, (p i * CT1LogReplay.logLower ((retained l r i)^2/q) + entropyLower (p i))

def DualPass (q l r C H : ℚ) (p : Fin 20 → ℚ) : Prop :=
  (∀ i, 0 ≤ p i ∧ p i ≤ 1 ∧ (retained l r i = 0 → p i = 0)) ∧
  (∑ i, p i)=20/(q+1) ∧
  0 ≤ omega q l p ∧ omega q l p ≤ 1 ∧
  dualUpper q l r C p ≤ H

instance (q l r C H : ℚ) (p : Fin 20 → ℚ) : Decidable (DualPass q l r C H p) := by
  unfold DualPass
  infer_instance

inductive DualCover : ℚ → ℚ → Type
  | cell {l r : ℚ} (p : Fin 20 → ℚ)
      (h : DualPass 2 l r (-0.3465735901 : ℚ) 0.11909450 p) : DualCover l r
  | split {l m r : ℚ} (a : DualCover l m) (b : DualCover m r) : DualCover l r


end UnivariateML.CT1StudentData
end
