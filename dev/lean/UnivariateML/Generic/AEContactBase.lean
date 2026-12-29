module

public import Mathlib.MeasureTheory.Measure.Haar.Basic
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Equal directional scores at competing maxima

A rational linear tilt between unequal derivatives would give a strict minimum
along one coordinate. Testing two sequences of translations suffices, so only
measurability of strict superlevel sets is needed, even at support contacts.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter
open scoped Topology Pointwise

namespace UnivariateML.AEContact

variable {n : ℕ}
abbrev Sample (n : ℕ) := Fin n → ℝ

def move (i : Fin n) (x : Sample n) (t : ℝ) := x + t • Pi.single i (1 : ℝ)

variable {P : Type*}

def Valid (f : ℝ → P → ℝ) (D : Set P) (x : Sample n) (p : P) : Prop :=
  p ∈ D ∧ ∀ i, 0 < f (x i) p

def total (f : ℝ → P → ℝ) (w : Fin n → ℕ) (x : Sample n) (p : P) :=
  ∑ i, (w i : ℝ) * Real.log (f (x i) p)

def Wins (f : ℝ → P → ℝ) (D : Set P) (w : Fin n → ℕ) (x : Sample n) (p : P) : Prop :=
  Valid f D x p ∧ ∀ q, Valid f D x q → total f w x q ≤ total f w x p
