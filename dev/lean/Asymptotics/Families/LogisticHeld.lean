module

public import Asymptotics.Families.Logistic
public import Asymptotics.Held.LocScale

set_option linter.style.header false

public section

open Set MeasureTheory

namespace Asymptotics.Logistic.Held

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
open Asymptotics.Held

/-- Both logistic held regimes: true means location held, false scale held. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law UnivariateML.LocScaleInstances.logisticLoss p)) (b : Bool)
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x z ↦ LocScale.logDensity UnivariateML.LocScaleInstances.logisticLoss x (locScaleFreeChart b p z))
      (locScaleFreeDomain b) m) :
    Consistent P m.estimate (locScaleFreeTruth b p) ∧
      Efficient P m.estimate (locScaleFreeTruth b p)
        ((LocScale.information UnivariateML.LocScaleInstances.logisticLoss p).submatrix
          (fun _ : Fin 1 ↦ if b then 1 else 0) (fun _ : Fin 1 ↦ if b then 1 else 0)) := by
  have h := locScale_mle_limit hp sample
    (LocScale.regular hp Logistic.strictConvex_loss.convexOn sample
      (Logistic.scoreMoments hp) (Logistic.remainderMoments hp)) b m hm
  rwa [locScaleFreeInformation_eq b UnivariateML.LocScaleInstances.logisticLoss hp] at h

end Asymptotics.Logistic.Held

end
