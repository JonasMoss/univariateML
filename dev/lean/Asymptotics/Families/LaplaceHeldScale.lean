module

public import Asymptotics.NonSmooth.Laplace
import all Asymptotics.NonSmooth.Laplace
public import Asymptotics.Held.LocScale

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Matrix

namespace Asymptotics.NonSmooth.Laplace

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

/-- With scale fixed at its true value, every asymptotically maximizing
location estimator has the inverse-information Gaussian limit. -/
theorem heldScale_mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p ∈ LocScale.domain)
    (sample : IIDSample P (LocScale.law loss p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample
      (fun x z ↦ UnivariateML.Laplace.logDensity (z 0) (p 1) x) univ m) :
    Consistent P m.estimate (Held.scalar (p 0)) ∧
      Efficient P m.estimate (Held.scalar (p 0))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0)) := by
  have ha : MaximizesInProbability sample
      (fun x z ↦ LocScale.logDensity loss x (Held.locScaleFreeChart false p z))
      (Held.locScaleFreeDomain false) m := by
    apply hm.congr
    intro n
    congr 1
    ext ω
    have he (z : U) : sampleLogLikelihood sample
        (fun x z ↦ LocScale.logDensity loss x (Held.locScaleFreeChart false p z)) n ω z =
        sampleLogLikelihood sample
          (fun x z ↦ UnivariateML.Laplace.logDensity (z 0) (p 1) x) n ω z := by
      apply Finset.sum_congr rfl
      intro i _
      change LocScale.logDensity loss (sample.obs i ω) (Held.locScaleFreeChart false p z) = _
      rw [logDensity_eq (show Held.locScaleFreeChart false p z ∈ LocScale.domain from hp)]
      rfl
    change (¬ (m.estimate n ω ∈ univ ∧ IsMaxOn _ univ _)) ↔
      (¬ (m.estimate n ω ∈ univ ∧ IsMaxOn _ univ _))
    rw [show sampleLogLikelihood sample (fun x z ↦ LocScale.logDensity loss x (Held.locScaleFreeChart false p z)) n ω = _ from funext he]
  have h := Held.locScale_mle_limit hp sample ((nonSmooth hp).toRegular sample) false m ha
  rw [Held.locScaleFreeInformation_eq false loss hp, information_eq hp] at h
  exact h

end Asymptotics.NonSmooth.Laplace
end
