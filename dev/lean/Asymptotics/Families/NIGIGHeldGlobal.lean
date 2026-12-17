module

public import Asymptotics.Families.NIGIGHeldProbability
public import Asymptotics.Families.NIGIGHeldLaw

set_option linter.style.header false

/-! # Global estimator law at positive-rate IG truth with fixed location

The joint report combines the held-location score, the error in the
three free chart coordinates, the refitted likelihood ratio and the
finite-attainment indicator. The raw selector uses the known threshold
and searches both orientations. The sign is used to express its report
in the coordinates of the true law.

## Deviations

The estimator may choose among ties. The supplied measurable rule
prefers the finite branch when both branches attain the supremum.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments
open NIGIGSelect (data data_measurable)
open NIGIGOrientation (sample)
open NIGLevySelect (Rule)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t σ μ : ℝ} {ν : Measure ℝ}

theorem choose_joint (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) (m : Rule true 0) :
    TendstoInDistribution (report s (fun n ω ↦ choose m (data s n ω))) atTop
      (NIGNoiseDecision.report (heldInformation h t) 2)
      (fun _ ↦ P) (multivariateGaussian 0 (heldInformation h t)) :=
  joint hh ht s
    (fun n ↦ (choose_measurable m n).comp_aemeasurable (data_measurable s n))
    (choose_success hh ht s m)

theorem joint_raw (he : σ = 1 ∨ σ = -1) (hh : 0 < h) (ht : 0 < t)
    (hl : HasLaw (fun x : ℝ ↦ σ * (x - μ)) (law h t) ν) (s : IIDSample P ν)
    (m : Rule true μ) :
    TendstoInDistribution (report (sample hl s) (fun n ω ↦ rawChoose m σ (data s n ω))) atTop
      (NIGNoiseDecision.report (heldInformation h t) 2)
      (fun _ ↦ P) (multivariateGaussian 0 (heldInformation h t)) :=
  joint hh ht (sample hl s)
    (fun n ↦ (rawChoose_measurable m σ n).comp_aemeasurable (data_measurable s n))
    (rawChoose_success he hh ht hl s m)

end Asymptotics.NIGIGHeld
