module

public import Asymptotics.Families.StudentHeldSmallDf

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Matrix
namespace Asymptotics.LstCauchyHeldMu
open StudentCommon StudentHeldRows StudentHeld StudentHeldSmallDf

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The held-location Cauchy truth is interior for the actual fitter:
the lower df restriction applies only when location is also free. -/
theorem mle_limit {p : V} (hp : p ∈ lstPositiveDomain) (_hdf : p 2 = 1)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 0) p z))
      (slice (twoFree 0) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 0) (twoFree 0)) :=
  lst_hold_mu hp sample m hmax

end Asymptotics.LstCauchyHeldMu
end
