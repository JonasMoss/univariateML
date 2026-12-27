module

public import Asymptotics.Families.FKMLBothBasic
public import Asymptotics.Families.FKMLStretchBasic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Coordinates for a free fractional shape and one nuisance parameter

## Deviations
Issue #114. The left shape is fractional. The Boolean selects free scale
when true and free location otherwise. The slow shape stays fixed.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def pivotAxis (k : Bool) (t : ℝ) : ScoreSpace :=
  if k then t⁻¹ • scaleAxisSS + fastAxisBoth else -(1 / t ^ 2) • locAxis + fastAxisBoth

/-- At a fixed normalized outward displacement m, vary the fractional shape by x. -/
def pivotStep (k : Bool) (t m x : ℝ) : ScoreSpace :=
  if k then (log (1 + m) + log (1 + x / t)) • scaleAxisSS + x • fastAxisBoth
  else (-m / t + (1 / (t + x) - 1 / t)) • locAxis + x • fastAxisBoth

def pivotFactor (k : Bool) (t m b : ℝ) :=
  if k then (m - b) / (1 + m) else -(m - b) / t

def pivotRef (k : Bool) (t r u : ℝ) :=
  if k then scaleScore t r u else locationScore t r u

def pivotGap (k : Bool) (g m : ℝ) := if k then (g + m) / (1 + m) else g + m

def pivotSpeed (k : Bool) (a r p : ℝ) :=
  ((if k then 1/a - gap a r p / (a*p^a) else 1/a) - log p) / (a * (1 + p^(1-a)*(1-p)^(r-1)))

theorem pivotStep_move (k : Bool) (q : Chart) {m x : ℝ}
    (hm : 0 < 1 + m) (hx : 0 < 1 + x / q.2.1) :
    move q (pivotStep k q.2.1 m x) =
      ((if k then q.1.1 else q.1.1 + q.1.2 * (-m / q.2.1 + (1 / (q.2.1 + x) - 1 / q.2.1)),
        if k then q.1.2 * ((1 + m) * (1 + x / q.2.1)) else q.1.2), q.2.1 + x, q.2.2) := by
  cases k <;> simp [move, pivotStep, locAxis, fastAxisBoth, scaleAxisSS, exp_add,
    exp_log hm, exp_log hx]

end Asymptotics.FKMLMixed
