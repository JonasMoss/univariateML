module

public import Asymptotics.Families.FKMLPivotCore
import all Asymptotics.Families.FKMLShiftPoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pointwise comparison outside the central interval

## Deviations
Issue #114. The clearance ratio j pertains to the reference endpoint only.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def pivotChange (k : Bool) (q : Chart) (p u m b x y c d : ℝ) :=
  pivotNet k q p u m b x - pivotNet k q p u b b y -
    8 * (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| -
    (pivotB k q.2.1 x - pivotB k q.2.1 y) * pivotRef k q.2.1 q.2.2 p +
    c * charge q.2.1 q.2.2 p m b -
    (pivotCut k q d m x p - pivotCut k q d b y p)

def pivotDiff (k : Bool) (q : Chart) (d p u : ℝ) :=
  if d ≤ p then |pivotRef k q.2.1 q.2.2 u - pivotRef k q.2.1 q.2.2 p| else 0

def PivotPoint (k : Bool) (q : Chart) (j : ℝ) : Prop :=
    ∃ c > (0 : ℝ), ∃ a > (0 : ℝ), ∃ W F : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧
      Measurable F ∧ Integrable F unitLaw ∧ (∀ p, 0 ≤ F p) ∧
      ∀ d > (0 : ℝ), d ≤ a → ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ m b x y : ℝ, |m| ≤ a → |b| ≤ a → |x| ≤ a → |y| ≤ a →
      gap q.2.1 q.2.2 u = pivotGap k (gap q.2.1 q.2.2 p) b →
      j * gap q.2.1 q.2.2 p ≤ gap q.2.1 q.2.2 p + b →
      0 < gap q.2.1 q.2.2 p + m →
      move q (pivotStep k q.2.1 m x) ∈ domain →
      0 < density (physical q p) (move q (pivotStep k q.2.1 m x)) →
      ‖pivotStep k q.2.1 b y‖ * |W p| < 1 →
      pivotChange k q p u m b x y c d ≤ outside d F p * (m ^ 2 + b ^ 2 + x ^ 2 + y ^ 2) +
        (c * (2 / d ^ 2) * (m ^ 2 + b ^ 2) + |m - b| * (2 * pivotDiff k q d p u))

end Asymptotics.FKMLMixed
