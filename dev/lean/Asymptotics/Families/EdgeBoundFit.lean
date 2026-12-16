module

public import Asymptotics.Families.EdgeBoundOpt

set_option linter.style.header false

/-! # Reporting contact with the shape bound

At a strictly positive increment, a local maximum has zero slope.
An upper bound on the absolute curvature therefore gives a quadratic
upper bound on the loss from increasing shape. This comparison survives
uniform convergence of the likelihood fields.

## Deviations

The bound concerns trials in a fixed window with widths either zero
or bounded away from zero. The true shape equals its lower bound.
-/

@[expose] public section

open MeasureTheory Filter Topology Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def BoundCurve (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ)
    (φ : ℝ → ℝ → ℝ) (v c : ℝ) : Prop :=
  ∀ B > (0 : ℝ), ∀ δ > (0 : ℝ), ∃ C > (0 : ℝ),
    Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A r,
      FreeExact L N φ v c v (fun i : Fin n ↦ s.obs i ω) D A r →
      |D| ≤ B → (A = 0 ∨ δ ≤ A) → ‖r‖ ≤ B → 0 < r 1 →
      ∀ u ∈ Icc (0 : ℝ) 1,
      let F := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) D A
      F r - C * u^2 ≤ F (r + u • shapeAxis)}) atTop (𝓝 0)

noncomputable def boundSample (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ)
    (φ : ℝ → ℝ → ℝ) (v c : ℝ) (D A : ℕ → Ω → ℝ) (r : ℕ → Ω → JointParam)
    (n : ℕ) (ω : Ω) : FreeReport × ℝ :=
  (freeSample s L N φ v c D A r n ω, if r n ω 1 = 0 then 1 else 0)

end Asymptotics.ThinEdge
