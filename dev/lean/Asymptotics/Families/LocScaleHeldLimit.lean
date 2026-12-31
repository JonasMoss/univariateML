module

public import Asymptotics.Families.LocScaleHeldWald
public import Asymptotics.Families.GQuantileDerivatives

set_option linter.style.header false

/-!
# Efficient estimation with coordinate holds in location-scale models

The held coordinates give a principal submatrix of score information.
Full-domain competitors are used to prove separation only.

## Deviations

This local result assumes the domination, calibration and full-support
conditions. Family applications must verify each at the specified truth.
-/

@[expose] public section

open MeasureTheory Asymptotics.Held
open Asymptotics.GQuantileDerivatives

namespace Asymptotics.GQuantileWald

variable {f : ℝ → ℝ} {C r : ℝ} {p : V} {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin d)

theorem coordinate_limit (hsup : FullSupport ν) (hp : p ∈ D) (hl : Law f p ν)
    (hf : ContDiff ℝ 2 f) (ht : Tail f C r) (he : Dominated ν f p)
    (s : IIDSample P ν) (e : Fin d ↪ Fin 2) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability s
      (fun x z ↦ L f x (chart (includeCoordinates e) p (freeTruth e p) z))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' D) m) :
    Consistent P m.estimate (freeTruth e p) ∧ Efficient P m.estimate (freeTruth e p)
      ((GQuantileDerivatives.information f ν p).submatrix e e) := by
  have hc := coordinate_consistent ht hl hp s e m hm
  obtain ⟨⟨loc⟩,mom,mean⟩ := GQuantileDerivatives.local_data hsup hp hl hf ht he
  exact coordinate_mle_limit_of_consistent loc mean mom (Set.Subset.refl _) e hc hm

end Asymptotics.GQuantileWald
end
