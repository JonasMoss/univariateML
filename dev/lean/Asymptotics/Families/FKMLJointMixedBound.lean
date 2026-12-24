module

public import Asymptotics.Families.FKMLJointTaylor
public import Asymptotics.Families.FKMLJointStationary

set_option linter.style.header false

/-!
# Local change in the FKML shape score

## Deviations
The comparison assumes that both fitted gaps are strictly positive.
-/

@[expose] public section
open Real Set Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

def MixedBound (t r : ℝ) : Prop :=
  ∃ C : ℝ, 0 < C ∧ ∃ S ∈ 𝓝 (truth t r), ∀ q ∈ S, ∀ p : ℝ,
    let y := gap t r (inside p)
    let z := gap r t (1 - inside p)
    0 < y + q.1.1 → 0 < z + q.1.2 →
    ‖vec (fittedScore t r q p) - vec (fittedScore t r ((0,0),q.2) p)‖ ≤
      C * (|q.1.1| + |q.1.2|) *
      (1 + |log y| + |log z| + |log (y + q.1.1)| + |log (z + q.1.2)|) *
      (1 + y⁻¹ + z⁻¹ + (y + q.1.1)⁻¹ + (z + q.1.2)⁻¹)

end Asymptotics.FKMLJoint
