module

public import Asymptotics.Families.FKMLShiftBasic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparison for a moving location and slow FKML shape

## Deviations
Issue #114. The proof compares to a measurable location-only reference.
The bounds in this module are intermediate properties of that comparison.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def locStep (q z : Chart) := (z.1.1 - q.1.1) / q.1.2

def targetLS (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (n : ℕ) (w : Ω) :=
  slowProjection (orient d q).2.1 (orient d q).2.2 (central s d q n w 2)

def slowError (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  √(n : ℝ) * ((orient d (Q n w)).2.2 - (orient d q).2.2)

def minLS (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (n : ℕ) (w : Ω) :=
  (n : ℝ) ^ (orient d q).2.1 * Threshold.sampleMin (gaps s d q) n w

def CloseLS (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (Q B : ℕ → Ω → Chart) : Prop :=
  ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
    |scaledShift d q B n w| ≤ R → |targetLS s d q n w| ≤ R → |minLS s d q n w| ≤ R →
      |scaledShift d q Q n w - scaledShift d q B n w| < ε ∧
      |slowError d q Q n w - targetLS s d q n w| < ε

def CompareLS (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (Q B : ℕ → Ω → Chart) : Prop :=
  let z := orient d q
  ∃ c > (0 : ℝ), ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
    |scaledShift d q B n w| ≤ R → |targetLS s d q n w| ≤ R →
      let m := locStep z (orient d (Q n w))
      let b := locStep z (orient d (B n w))
      let X := slowError d q Q n w
      let Y := targetLS s d q n w
      c * ((X - Y) ^ 2 + ∑ i ∈ Finset.range n,
        charge z.2.1 z.2.2 ((fromSide s d).obs i w) m b) ≤ ε * (1 + X ^ 2)

end Asymptotics.FKMLMixed
