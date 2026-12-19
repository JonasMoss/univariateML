module

public import Asymptotics.Families.SkewTFaceCurvature
public import Asymptotics.Families.SkewTFaceTieRules

set_option linter.style.header false

/-! # Exact skew-t versus skew-normal selection

Compare two measurable tie rules. One prefers finite degrees of freedom,
the other prefers a skew-normal fit. Their simultaneous score rules force
all maximizers to agree on the branch with high probability.

## Deviations

This excludes cross-branch ties asymptotically. It does not assert
uniqueness within either branch. The true slant is finite and nonzero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTFace
noncomputable section

open Singular.SkewNormal (directDomain)
open SkewNormalInterior (law)
open Twopiece3NormalDirect (V N)
open SkewTHalfAttainment (finiteChart)
open Face Face.ExactSelection ProbabilityTheory
variable {p : N} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (law p)} {m r : EstimatorSequence Ω V}

theorem exact_selection (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (hm : Choice univ s m) :
    (∀ᶠ i in highProbability P, m.estimate i.1 i.2 3 = 0 ↔ decidingScore s i.1 i.2 ≤ 0) ∧
    Tendsto (fun n ↦ P {ω | m.estimate n ω 3 = 0}) atTop (𝓝 (1 / 2)) :=
  decision hp ha (curvature hp) hm

set_option linter.unusedVariables false in
/-- Compatibility wrapper. The tie rule itself also works at zero slant. -/
theorem prefer_face (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (hm : Choice univ s m) (hr : Choice nullSet s r) :
    ∃ a : EstimatorSequence Ω V, ∀ᶠ i in highProbability P,
      Wins univ s i.1 i.2 (a.estimate i.1 i.2) ∧
      ((∃ q ∈ nullSet, Wins univ s i.1 i.2 q) ↔ a.estimate i.1 i.2 3 = 0) :=
  prefer_face_any hp hm hr

theorem all_branches (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (s : IIDSample P (law p)) :
    ∀ᶠ i in highProbability P, ∀ q, Wins univ s i.1 i.2 q →
      (q ∈ nullSet ↔ decidingScore s i.1 i.2 ≤ 0) ∧
      (q ∈ finiteChart ↔ 0 < decidingScore s i.1 i.2) := by
  exact all_branches_of_sign hp (Z := decidingScore s) (fun _ hm ↦ (exact_selection hp ha hm).1)

theorem branch_probabilities (hp : p ∈ directDomain) (ha : p 2 ≠ 0)
    (s : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {ω | ∃ q ∈ nullSet, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {ω | ∃ q ∈ finiteChart, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨σ, hσ, hs⟩ := score_limit hp ha s
  exact branch_probabilities_of_sign hp hσ hs (all_branches hp ha s)

end
end Asymptotics.SkewTFace
end
