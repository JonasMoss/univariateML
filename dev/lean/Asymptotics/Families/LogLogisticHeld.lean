module

public import Asymptotics.LogLocScale.LogLogistic
public import Asymptotics.Held.LogLocScale
public import Asymptotics.Families.LogisticHeld

set_option linter.style.header false

public section

open MeasureTheory

namespace Asymptotics.LogLocScale.LogLogistic.Held

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
open Asymptotics.Held

/-- Held scale (true) and held shape (false), in physical free coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ shapeScaleDomain)
    (sample : IIDSample P (law r)) (b : Bool) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun y z ↦ logDensity y (shapeScaleFreeChart b r z)) shapeScaleFreeDomain m) :
    Consistent P m.estimate (shapeScaleFreeTruth b r) ∧
      Efficient P m.estimate (shapeScaleFreeTruth b r)
        ((information r).submatrix
          (fun _ : Fin 1 ↦ if b then 0 else 1) (fun _ : Fin 1 ↦ if b then 0 else 1)) := by
  have hp := (toLatent_mem false r).mpr hr
  have h := shapeScale_mle_limit (g := UnivariateML.LocScaleInstances.logisticLoss) false b hr
    (fun s ↦ LocScale.regular hp Logistic.strictConvex_loss.convexOn s (Logistic.scoreMoments hp) (Logistic.remainderMoments hp)) sample m hm
  rwa [shapeScaleFreeInformation_eq false b UnivariateML.LocScaleInstances.logisticLoss hr] at h

end Asymptotics.LogLocScale.LogLogistic.Held

end
