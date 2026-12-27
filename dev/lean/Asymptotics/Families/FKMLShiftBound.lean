module

public import Asymptotics.Families.FKMLShiftData
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform criterion bound for the joint location and shape comparison

## Deviations
Issue #114. The reference location error b must be in a bounded fast
window. There is no rate restriction on the two fitted errors m and x.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def BoundLS (s : IIDSample P unitLaw) (q : Chart) : Prop :=
  ∃ c > (0 : ℝ), ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∃ K > (0 : ℝ),
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m b x y : ℝ,
      |m| ≤ δ → |b| ≤ δ → |x| ≤ δ → |y| ≤ δ →
      |(n : ℝ) ^ q.2.1 * b| ≤ R → |√(n : ℝ) * y| ≤ R →
      DataLS q (fun i ↦ s.obs i w) n m b x y →
      c * ((√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 +
        ∑ i ∈ Finset.range n, charge q.2.1 q.2.2 (s.obs i w) m b) ≤
      ε * ((n : ℝ) * (x ^ 2 + y ^ 2)) + K * n * b ^ 2

end Asymptotics.FKMLMixed
