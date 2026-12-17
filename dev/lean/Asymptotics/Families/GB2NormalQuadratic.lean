module

public import Asymptotics.Families.EMGNormalMomentsLaw
import all Asymptotics.Families.Supp3BhattVarianceChart

set_option linter.style.header false

/-! # The GB2 score quadratic at lognormal truth

The same experiment describes Feller–Pareto after subtracting the held
minimum. The coordinates are standardized mode shift, log curvature
scale shift, signed shape and nonnegative height. After adjusting the
first two coordinates for shape, the height score is minus fifteen times
the convolution quartic score. Thus both signs of skew are available on
the boundary.

## Deviations

This is deterministic optimization of the score quadratic. Approximating
the closed likelihood and localizing its maximizers require separate work.
-/

@[expose] public section

namespace Asymptotics.GB2NormalQuadratic
open EMGNormalMoments

abbrev Chart := ℝ × ℝ × ℝ × ℝ

noncomputable def signed (z : V) := 3 * z 2 / 2

noncomputable def height (z : V) := max (-90 * z 3) 0

noncomputable def fit (z : V) : Chart :=
  (z 0 - signed z, z 1 / 2 - height z / 2, signed z, height z)

/-- Twice the gain over the fitted lognormal in the quadratic experiment. -/
noncomputable def gain (z : V) := 2 * (signed z)^2 / 3 + (height z)^2 / 6

/-- Twice the gain over the specified truth in the quadratic experiment. -/
noncomputable def fullGain (z : V) := (z 0)^2 + (z 1)^2 / 2 + gain z

noncomputable def linear (z : V) (a : Chart) :=
  let (u,v,x,h) := a
  (u+x) * z 0 + (v+h/2) * z 1 + x * z 2 - 15 * h * z 3

/-- Twice the local log likelihood ratio in the quadratic experiment. -/
noncomputable def objective (z : V) (a : Chart) :=
  let (u,v,x,h) := a
  2 * linear z a - ((u+x)^2 + 2 * (v+h/2)^2 + 2 * x^2 / 3 + h^2 / 6)

theorem linear_score (y u v x h : ℝ) :
    linear (score y) (u,v,x,h) =
      u*y + v*(y^2-1) + x*y^3/3 + h*(y^4-3)/12 := by
  simp [linear, score, LeftEMGHighPolynomial.p3, Supp3BhattVarianceChart.score]
  ring

theorem height_nonneg (z : V) : 0 ≤ height z := le_max_right _ _

theorem height_pos_iff (z : V) : 0 < height z ↔ z 3 < 0 := by
  rw [height, lt_max_iff]
  simp only [lt_self_iff_false, or_false]
  constructor <;> intro h <;> linarith

theorem objective_fit (z : V) : objective z (fit z) = fullGain z := by
  simp only [fit, objective, linear, fullGain, gain, signed, height]
  rcases le_total (-90*z 3) 0 with h|h
  · rw [max_eq_right h]
    ring
  · rw [max_eq_left h]
    ring

end Asymptotics.GB2NormalQuadratic
