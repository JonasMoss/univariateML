module

public import Asymptotics.Families.FKMLShiftBridge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing the global location and shape fit to a feasible trial

## Deviations
Issue #114. The trial is based at the location-only optimum.
The slow shape is moved by its projected Gaussian optimizer.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def lossLS (q : Chart) (p u : ℕ → ℝ) (n : ℕ) (m b x : ℝ) :=
  (∑ i ∈ Finset.range n, net q (p i) (u i) m b x) +
    n * info q.2.1 q.2.2 2 2 * x ^ 2 / 2

def DataLS (q : Chart) (p : ℕ → ℝ) (n : ℕ) (m b x y : ℝ) :=
  move q (stepLS m x) ∈ domain ∧
  (∀ i < n, 0 < density (physical q (p i)) (move q (stepLS m x))) ∧
  (∀ i < n, 0 < gap q.2.1 q.2.2 (p i) - q.2.1 * m) ∧
  ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
    gap q.2.1 q.2.2 (u i) = gap q.2.1 q.2.2 (p i) - q.2.1 * b) ∧
    info q.2.1 q.2.2 2 2 / 2 * (√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 ≤
      lossLS q p u n m b x - lossLS q p u n b b y

end Asymptotics.FKMLMixed
