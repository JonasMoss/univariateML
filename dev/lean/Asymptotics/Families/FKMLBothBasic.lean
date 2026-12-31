module

public import Asymptotics.Families.FKMLShiftBasic
public import Asymptotics.Families.FKMLFastLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint shape coordinates at fixed FKML location and scale

## Deviations
Issue #114. The fast end is on the left. Both shape errors are
additive in the original shape coordinates.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def fastAxisBoth : ScoreSpace := EuclideanSpace.single 2 1

def stepBoth (m x : ℝ) : ScoreSpace := m • fastAxisBoth + x • slowAxis

theorem stepBoth_move (q : Chart) (m x : ℝ) :
    move q (stepBoth m x) = (q.1, q.2.1 + m, q.2.2 + x) := by
  simp [move, stepBoth, fastAxisBoth, slowAxis]

theorem stepBoth_norm (m x : ℝ) : ‖stepBoth m x‖ ≤ |m| + |x| := by
  simpa [stepBoth, norm_smul, norm_slowAxis, show ‖fastAxisBoth‖ = 1 by simp [fastAxisBoth]] using
    norm_add_le (m • fastAxisBoth) (x • slowAxis)

theorem stepBoth_inner (t r p m x : ℝ) :
    ⟪scoreVector t r p, stepBoth m x⟫ =
      m * leftScore t r p + x * rightScore t r p := by
  rw [stepBoth, inner_add_right, real_inner_smul_right, real_inner_smul_right, slow_inner]
  simp [fastAxisBoth, EuclideanSpace.inner_single_right, scoreVector]

/-- Remove the fast score at a reference optimum and the slow score at truth. -/
def bothNet (q : Chart) (p u m b x : ℝ) :=
  logAt q p (stepBoth m x) - logAt q p (stepBoth b 0) -
    (m - b) * leftScore (q.2.1 + b) q.2.2 u - x * rightScore q.2.1 q.2.2 p

theorem bothNet_eq (q : Chart) (p u m b x : ℝ) :
    bothNet q p u m b x =
      FKMLRegular.residual q (stepBoth m x) p - FKMLRegular.residual q (stepBoth b 0) p -
      (m - b) * (leftScore (q.2.1 + b) q.2.2 u - leftScore q.2.1 q.2.2 p) := by
  simp only [bothNet, FKMLRegular.residual, stepBoth_inner]
  ring

end Asymptotics.FKMLMixed
