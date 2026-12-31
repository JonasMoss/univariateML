module

public import Asymptotics.Families.FKMLMultiChart
public import Asymptotics.Families.FKMLPivotBasic
public import Asymptotics.Families.FKMLShiftBasic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Relative likelihood bound in the mixed FKML chart

## Deviations
Issue #114. This defines an analytic condition for the joint comparison.
The reference displaces either location or scale and is stationary in
that coordinate unless both endpoints coincide. Neither candidate needs to maximize the likelihood.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- The central contrast is quadratic up to a relative error. A change
of the fast endpoint pays an additional sum of squared relative changes. -/
def MultiBound (k : Bool) (s : IIDSample P unitLaw) (q : Chart) : Prop :=
  ∀ R > (0 : ℝ), ∃ c > (0 : ℝ), ∀ ε > (0 : ℝ), ∃ δ > (0 : ℝ), ∃ K > (0 : ℝ),
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ (m b : ℝ) (x y : V),
      |m| ≤ δ → |b| ≤ δ → ‖x‖ ≤ δ → ‖y‖ ≤ δ →
      |(n : ℝ) ^ q.2.1 * b| ≤ R → ‖√(n : ℝ) • y‖ ≤ R →
      (∀ i < n, (1 + R)⁻¹ * gap q.2.1 q.2.2 (s.obs i w) ≤ gap q.2.1 q.2.2 (s.obs i w) + b) →
      (k = true → q.2.1 * x 0 = x 1) → (k = true → q.2.1 * y 0 = y 1) →
      multiChart k q m x ∈ domain → multiChart k q b y ∈ domain →
      (∀ i < n, 0 < density (physical q (s.obs i w)) (multiChart k q m x)) →
      (∀ i < n, 0 < gap q.2.1 q.2.2 (s.obs i w) + m) →
      ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap q.2.1 q.2.2 (u i) = pivotGap k (gap q.2.1 q.2.2 (s.obs i w)) b) →
      pivotFactor k q.2.1 m b * (∑ i ∈ Finset.range n, pivotRef k q.2.1 q.2.2 (u i)) = 0 →
      let L := fun (a : ℝ) (v : V) ↦ ∑ i ∈ Finset.range n,
        logAt q (s.obs i w) (multiStep k q.2.1 a (v 0) (v 1) (v 2))
      let C := criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info q.2.1 q.2.2))
        (normalizedScore s (score q.2.1 q.2.2) n w)
      L m x - L b y + c * (∑ i ∈ Finset.range n, charge q.2.1 q.2.2 (s.obs i w) m b) ≤
        C (√(n : ℝ) • y) - C (√(n : ℝ) • x) +
          ε * ((n : ℝ) * (‖x‖ ^ 2 + ‖y‖ ^ 2)) + K * n * b ^ 2

end Asymptotics.FKMLMixed
