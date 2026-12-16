module

public import Asymptotics.Basic.Model
public import Mathlib.Analysis.Calculus.Deriv.Basic

set_option linter.style.header false

/-! # Identifying a vanishing width from the first edge mark

The intensity scaling is absorbed into the loss. For a positive width
and surplus above the first mark, the first residual exceeds one. Only
this part of the loss enters the derivative test.

## Deviations

These hypotheses concern the limiting optimization problem.
-/

@[expose] public section
open Set
namespace Asymptotics.ThinEdge

structure IdentifyingLoss (loss d : ℝ → ℝ) : Prop where
  nonneg : ∀ x : ℝ, 0 ≤ x → 0 ≤ loss x
  pos : ∀ x : ℝ, 0 < x → 0 < loss x
  continuous : ContinuousOn loss (Ici 0)
  deriv : ∀ x : ℝ, 1 < x → HasDerivAt loss (d x) x
  slope : ∀ w : ℝ, 0 < w → StrictMonoOn (fun u ↦ u * d (1 + w * u)) (Ioi 0)

end Asymptotics.ThinEdge
