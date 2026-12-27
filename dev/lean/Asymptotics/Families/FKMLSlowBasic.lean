module

public import Asymptotics.Families.FKMLRegularBartlett
public import Asymptotics.Families.FKMLRegularInverse

set_option linter.style.header false

/-!
# The slow FKML shape direction with the fast endpoint fixed

## Deviations
Issue #114. The fractional end is on the left. Only the right shape
varies, so the left tail of the quantile has zero parameter increment.
-/

@[expose] public section
noncomputable section
open Real Set
open RealInnerProductSpace
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLRegular

def slowAxis : ScoreSpace := EuclideanSpace.single 3 1

theorem norm_slowAxis : ‖slowAxis‖ = 1 := by simp [slowAxis]

theorem slow_inner (a b p : ℝ) : ⟪scoreVector a b p, slowAxis⟫ = rightScore a b p := by
  simp [slowAxis, EuclideanSpace.inner_single_right, scoreVector]

/-- The inverse displacement needs only the cost of the varying tail. -/
def SlowReady (q : Chart) (p s : ℝ) : Prop :=
  s * (1 + |log p|) ≤ 1 ∧ s * (1 + |log (1 - p)|) ≤ 1 ∧
  s * cost q.2.2 (1 - p) ≤ min p (1 - p) * slopeQ q.2.1 q.2.2 p ∧
  ∀ h : ScoreSpace, h 0 = 0 → h 1 = 0 → h 2 = 0 → ‖h‖ ≤ s →
    inverseAt q h p (‖h‖ / s)

end Asymptotics.FKMLRegular
