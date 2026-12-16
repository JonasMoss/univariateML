module

public import Asymptotics.Families.BroadBasic

set_option linter.style.header false

/-! # Broad log-scale derivatives at held shape

The coordinate is log scale relative to truth. The curvature is the
negative second derivative of one observation's log likelihood.

## Deviations

This interface keeps the shape fixed. The score and curvature functions
take the observation as their first argument and log scale as their second.
-/

@[expose] public section

open Set Real MeasureTheory
namespace Asymptotics.ThinEdge

noncomputable def scaleLog (φ : ℝ → ℝ) (x r : ℝ) := -r - φ (x / exp r)

structure ScaleLoss (ν : Measure ℝ) (φ : ℝ → ℝ) (S J : ℝ → ℝ → ℝ) (I : ℝ) : Prop where
  score : ∀ x, 0 < x → ∀ r, HasDerivAt (scaleLog φ x) (S x r) r
  curvature : ∀ x, 0 < x → ∀ r, HasDerivAt (S x) (-J x r) r
  cont : ∀ x, Continuous (J x)
  meas : ∀ r, Measurable (fun x ↦ J x r)
  bound : ∃ H : ℝ → ℝ, Integrable H ν ∧ ∀ x r, |r| ≤ 1 → |J x r| ≤ H x
  info : (∫ x, J x 0 ∂ν) = I
  pos : 0 < I

end Asymptotics.ThinEdge
