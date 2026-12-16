module

public import Asymptotics.Families.EdgeNormalizer
public import Asymptotics.Families.BroadExpansion

set_option linter.style.header false

/-! # Held-shape likelihood in local coordinates

In unit broad scale let D = n c d, A = n a and r = √n log b. The
likelihood gain includes the exact log normalizer and clipped broad
observations. The loss L acts on scaled depths, φ on original residuals.

## Deviations

At A = 0 the formula is the likelihood gain only on admissible trials,
where D is at most the first scaled depth. At n = 0 the value is zero.
-/

@[expose] public section

open Real
namespace Asymptotics.ThinEdge

noncomputable def heldGain (L φ : ℝ → ℝ) (c : ℝ) {n : ℕ} (x : Fin n → ℝ) (D A r : ℝ) :=
  sampleGain L (fun i ↦ c * n * x i) D A (exp (r / sqrt n))
    (∑ i, broadGain φ (x i) (D / (n * c)) (r / sqrt n))

end Asymptotics.ThinEdge
