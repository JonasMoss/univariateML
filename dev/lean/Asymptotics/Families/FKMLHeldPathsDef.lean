module

public import Asymptotics.Families.FKMLHeldResidual
public import Asymptotics.Families.FKMLHeldSelection

set_option linter.style.header false

/-! # Scaled path estimates for held physical parameters

The absolute endpoint score is controlled by a multiple of the norm of
the aggregate fitted shape score.

## Deviations
These definitions do not impose a convergence rate on the shape score.
-/

@[expose] public section
noncomputable section
open MeasureTheory Filter Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
namespace Asymptotics.FKMLHeld

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def size (s : IIDSample P unitLaw) (t r : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  ‖∑ j ∈ Finset.range n, fittedScore t r (toChart t r (Q n w)) (s.obs j w)‖

def Paths (t r : ℝ) (s : IIDSample P unitLaw) (H Z : ℕ → Ω → ℝ) : Prop :=
  ∃ K C η D : ℝ, 0 < K ∧ 0 < C ∧ 0 < η ∧ 0 < D ∧ ∃ G : ℝ → ℝ,
    Measurable G ∧ Integrable G unitLaw ∧ (∀ x, 0 ≤ G x) ∧
    ∀ᶠ i in highProbability P, LooseControl t r K C η (D * Z i.1 i.2 / (i.1 : ℝ)^t) G
      (fun j ↦ s.obs j i.2) i.1 (H i.1 i.2)

end Asymptotics.FKMLHeld
