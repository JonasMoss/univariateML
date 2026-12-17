module

public import Asymptotics.Families.EdgeBothLapGain
public import Asymptotics.Families.EdgeBothLapRoot

set_option linter.style.header false

/-! # Exact contact report for the constrained half-Laplace fit

The first depth determines the fitted join and both widths.
The shape bound is active, and the likelihood gain is determined by
the first depth and the empirical mean.

## Deviations

The report is stated in oriented unit coordinates. It records the
strict positivity of the narrow width separately.
-/

@[expose] public section

open MeasureTheory Real Filter Topology
namespace Asymptotics.ThinEdge

def LapSelected {n : ℕ} (x : Fin n → ℝ) (D A : ℝ) (r : JointParam) : Prop :=
  let y := ⨅ i, x i
  D = n * y ∧ A = n * lapRoot y ∧
  freeGain (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 x D A r =
    n * lapGain (lapMean x) (lapRoot y) ∧ 0 < A ∧ jointTrial 1 n r 1 = 1

end Asymptotics.ThinEdge
