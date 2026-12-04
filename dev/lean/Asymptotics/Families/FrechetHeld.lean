module

public import Asymptotics.Families.Frechet
public import Asymptotics.Families.InvWeibullHeld

set_option linter.style.header false

public section

open MeasureTheory
open Asymptotics.Held

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

/-- With the threshold fixed, either remaining coefficient can be held.
The information is the physical-coordinate principal submatrix of the
inverse-Weibull information. True means free shape; false means free scale. -/
theorem held_threshold_single_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ LogLocScale.shapeScaleDomain)
    (sample : IIDSample P (LogLocScale.InvWeibull.law r))
    (b : Bool) (m : EstimatorSequence Ω U)
    (hmax : MaximizesInProbability sample
      (fun y z ↦ UnivariateML.Frechet.logDensity
        ((shapeScaleFreeChart b r z) 0) ((shapeScaleFreeChart b r z) 1) (y:ℝ))
      shapeScaleFreeDomain m) :
    Consistent P m.estimate (shapeScaleFreeTruth b r) ∧
      Efficient P m.estimate (shapeScaleFreeTruth b r)
        ((LogLocScale.InvWeibull.information r).submatrix
          (fun _ : Fin 1 ↦ if b then 0 else 1) (fun _ : Fin 1 ↦ if b then 0 else 1)) := by
  apply LogLocScale.InvWeibull.Held.mle_limit hr sample b m
  apply hmax.congr
  intro n
  congr 1
  ext ω
  change (¬ (m.estimate n ω ∈ shapeScaleFreeDomain ∧ IsMaxOn _ _ _)) ↔
    (¬ (m.estimate n ω ∈ shapeScaleFreeDomain ∧ IsMaxOn _ _ _))
  apply not_congr
  apply and_congr_right
  intro hm
  rw [isMaxOn_iff,isMaxOn_iff]
  have he (z : U) (hz : z ∈ shapeScaleFreeDomain) :
      sampleLogLikelihood sample (fun y z ↦ LogLocScale.InvWeibull.logDensity y
        (shapeScaleFreeChart b r z)) n ω z =
      sampleLogLikelihood sample (fun y z ↦ UnivariateML.Frechet.logDensity
        ((shapeScaleFreeChart b r z) 0) ((shapeScaleFreeChart b r z) 1) (y:ℝ)) n ω z := by
    have hchart : shapeScaleFreeChart b r z ∈ LogLocScale.shapeScaleDomain := by
      have h : 0 < z 0 := hz
      have h0 := hr.1
      have h1 := hr.2
      cases b <;> simp [shapeScaleFreeChart,LogLocScale.shapeScaleDomain,h,h0,h1]
    unfold sampleLogLikelihood
    exact Finset.sum_congr rfl fun i _ ↦ gap_logDensity_eq _ hchart
  constructor <;> intro h z hz
  · rw [he z hz,he _ hm]
    exact h z hz
  · rw [← he z hz,← he _ hm]
    exact h z hz

end Asymptotics.Frechet

end
