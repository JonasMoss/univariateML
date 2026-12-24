module

public import Asymptotics.LocScale.Gumbel
public import Asymptotics.Held.LocScale

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Gumbel.Held

open Asymptotics.Gumbel
local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- Restrict the same regular likelihood as in the full fit. -/
theorem regular {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (LocScale.law loss p)) :
    RegularConcaveLikelihood sample (LocScale.sourcePoint (LocScale.toSource p)
      (LocScale.toSource_mapsTo hp)) (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.sourceInformation loss p) :=
  Gumbel.sourceRegular hp sample

/-- Both held Gumbel regimes: true means location held, false scale held. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (b : Bool)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ LocScale.logDensity loss x (Asymptotics.Held.locScaleFreeChart b p z))
      (Asymptotics.Held.locScaleFreeDomain b) m) :
    Consistent P m.estimate (Asymptotics.Held.locScaleFreeTruth b p) ∧
      Efficient P m.estimate (Asymptotics.Held.locScaleFreeTruth b p)
        ((LocScale.information loss p).submatrix
          (fun _ : Fin 1 ↦ if b then 1 else 0) (fun _ : Fin 1 ↦ if b then 1 else 0)) := by
  have h := Asymptotics.Held.locScale_mle_limit hp sample (regular hp sample) b m hm
  rwa [Asymptotics.Held.locScaleFreeInformation_eq b loss hp] at h

end Asymptotics.Gumbel.Held
end
