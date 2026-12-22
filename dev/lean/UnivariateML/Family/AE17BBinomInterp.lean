module

public import Mathlib.MeasureTheory.Integral.Bochner.Set
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.Analysis.SpecialFunctions.Exp

/-!
# Interpolated harmonic sums for the beta-binomial curvature proof

`H a x` and `J a x` interpolate `∑ j < k, 1/(a+j)` and `∑ j < k, 1/(a+j)^2` in the count.
The written proof is `dev/research/evaluations/2026-12-13-bbinom-uniqueness.md`. It uses the
coordinate `z = x / (a * H a x)` and the height `H a x / (a * J a x)`.
-/

@[expose] public section

open Set MeasureTheory

namespace UnivariateML.AE17BBinomInterp

/-- The interpolated harmonic sum. -/
noncomputable def H (a x : ℝ) : ℝ :=
  ∫ s in Ioi (0 : ℝ), Real.exp (-a*s) * ((1-Real.exp (-x*s))/(1-Real.exp (-s)))

/-- The interpolated sum of squared reciprocals. -/
noncomputable def J (a x : ℝ) : ℝ :=
  ∫ s in Ioi (0 : ℝ), s * Real.exp (-a*s) * ((1-Real.exp (-x*s))/(1-Real.exp (-s)))

/-- The count coordinate of the written proof. -/
noncomputable def z (a x : ℝ) : ℝ := x/(a*H a x)

/-- The height that is strictly concave in the count coordinate. -/
noncomputable def height (a x : ℝ) : ℝ := H a x/(a*J a x)

/-- Concavity half of the interpolation lemma: a strictly concave function on `[1, ∞)` whose
graph is `(z a x, height a x)` for `x ≥ 1`. -/
def ConcaveHalf : Prop :=
  ∀ a > 0, ∃ F : ℝ → ℝ, StrictConcaveOn ℝ (Ici 1) F ∧ ∀ x ≥ 1, F (z a x) = height a x

/-- Monotonicity half of the interpolation lemma: at a common coordinate above one, the height
increases strictly with the shape. -/
def MonotoneHalf : Prop :=
  ∀ a c x y : ℝ, 0 < a → a < c → 1 ≤ x → 1 ≤ y → z a x = z c y → 1 < z a x →
    height a x < height c y

end UnivariateML.AE17BBinomInterp
