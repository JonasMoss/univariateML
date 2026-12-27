module

public import Asymptotics.Families.FKMLShiftBasic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Relative scale and slow-shape coordinates

## Deviations
Issue #114. The fast end is on the left. Location and the fractional
shape stay at truth. Scale changes by a factor of one plus m.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def scaleAxisSS : ScoreSpace := EuclideanSpace.single 1 1

def stepSS (m x : ℝ) : ScoreSpace := log (1 + m) • scaleAxisSS + x • slowAxis

theorem stepSS_move (q : Chart) (m x : ℝ) (hm : 0 < 1 + m) :
    move q (stepSS m x) = ((q.1.1, q.1.2 * (1 + m)), q.2.1, q.2.2 + x) := by
  simp [move, stepSS, scaleAxisSS, slowAxis, exp_log hm]

theorem stepSS_inner (t r p m x : ℝ) :
    ⟪scoreVector t r p, stepSS m x⟫ =
      log (1 + m) * scaleScore t r p + x * rightScore t r p := by
  rw [stepSS, inner_add_right, real_inner_smul_right, real_inner_smul_right, slow_inner]
  simp [scaleAxisSS, EuclideanSpace.inner_single_right, scoreVector]

/-- The reference score uses the relative change of the inverse scale. -/
def stretchNet (q : Chart) (p u m b x : ℝ) :=
  logAt q p (stepSS m x) - logAt q p (stepSS b 0) -
    (m - b) / (1 + m) * scaleScore q.2.1 q.2.2 u - x * rightScore q.2.1 q.2.2 p

theorem stretch_log_lower {m b : ℝ} (hm : 0 < 1 + m) (hb : 0 < 1 + b) :
    (m - b) / (1 + m) ≤ log (1 + m) - log (1 + b) := by
  have h := log_le_sub_one_of_pos (div_pos hb hm)
  rw [log_div hb.ne' hm.ne'] at h
  rw [show (m - b) / (1 + m) = 1 - (1 + b) / (1 + m) by field_simp; ring]
  linarith

end Asymptotics.FKMLMixed
