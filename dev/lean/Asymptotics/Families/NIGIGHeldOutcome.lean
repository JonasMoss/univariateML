module

public import Asymptotics.Families.NIGIGHeldQuadratic
public import Asymptotics.Families.NIGIGHeldRule
public import Asymptotics.Families.NIGIGHeldRestricted
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact comparison at a positive-rate IG truth with fixed location

## Deviations

The observations are positively oriented distances from the threshold.
The event controls all winners without imposing uniqueness.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGIGApprox
open NIGIGSelect (data)
open NIGLevySelect (Finite IGWin)

noncomputable def error (h t : ℝ) (n : ℕ) (c : Param) :=
  lower (√(n:ℝ) • shift h t c)

noncomputable def refit {n : ℕ} (y : Fin n → ℝ) : Param :=
  ((restrictedFit y).1,(restrictedFit y).2,0,0)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h t : ℝ}

def Close (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (ε : ℝ) (face : Bool) (c : Param) :=
  ‖error h t n c - opt h t face (Z s n ω)‖ < ε ∧
    |gain h t (data s n ω) c + loss3 h t (Z s n ω) (opt h t face (Z s n ω))| < ε

def Exact (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (ε : ℝ) : Prop :=
  (Finite true 0 (data s n ω) ↔ 0 < signal s n ω) ∧
  (IGWin true 0 (data s n ω) ↔ signal s n ω < 0) ∧ signal s n ω ≠ 0 ∧
  (∀ c, Win (data s n ω) c → Close s n ω ε false c) ∧
  Close s n ω ε true (refit (data s n ω))

end Asymptotics.NIGIGHeld
