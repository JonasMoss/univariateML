module

public import Asymptotics.Families.FKMLSlowLimit
public import Asymptotics.Families.FKMLMixedScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint location and slow-shape coordinates

## Deviations
Issue #114. The fast end is on the left. The location offset is in
scale units. Scale and the fast shape stay at truth.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def locAxis : ScoreSpace := EuclideanSpace.single 0 1

def stepLS (m x : ℝ) : ScoreSpace := m • locAxis + x • slowAxis

theorem stepLS_move (q : Chart) (m x : ℝ) :
    move q (stepLS m x) = ((q.1.1 + q.1.2 * m, q.1.2), q.2.1, q.2.2 + x) := by
  simp [move, stepLS, locAxis, slowAxis]

theorem stepLS_norm (m x : ℝ) : ‖stepLS m x‖ ≤ |m| + |x| := by
  simpa [stepLS, norm_smul, norm_slowAxis, show ‖locAxis‖ = 1 by simp [locAxis]] using
    norm_add_le (m • locAxis) (x • slowAxis)

theorem stepLS_inner (t r p m x : ℝ) :
    ⟪scoreVector t r p, stepLS m x⟫ =
      m * locationScore t r p + x * rightScore t r p := by
  rw [stepLS, inner_add_right, real_inner_smul_right, real_inner_smul_right, slow_inner]
  simp [locAxis, EuclideanSpace.inner_single_right, scoreVector]

def charge (t r p m b : ℝ) := ((m - b) / (gap t r p + |m| + |b|)) ^ 2

/-- Difference from the reference fit, after removing the location score
at the reference and the slow score at truth. -/
def net (q : Chart) (p u m b x : ℝ) :=
  logAt q p (stepLS m x) - logAt q p (stepLS b 0) -
    (m - b) * locationScore q.2.1 q.2.2 u - x * rightScore q.2.1 q.2.2 p

theorem net_eq (q : Chart) (p u m b x : ℝ) :
    net q p u m b x =
      FKMLRegular.residual q (stepLS m x) p - FKMLRegular.residual q (stepLS b 0) p -
      (m - b) * (locationScore q.2.1 q.2.2 u - locationScore q.2.1 q.2.2 p) := by
  simp only [net, FKMLRegular.residual, stepLS_inner]
  ring

end Asymptotics.FKMLMixed
