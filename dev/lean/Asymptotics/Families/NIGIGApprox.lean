module

public import Asymptotics.Families.NIGSecondIGTrace

set_option linter.style.header false

/-! # Approximate global fits at inverse Gaussian truth

An ordinary finite trial must reach the full sample log likelihood
supremum to within 1/n with probability tending to one.

## Deviations

Exact finite attainment is not required. The tolerance applies to the
total log likelihood.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIG3Failure UnivariateML.NIGFaces
open UnivariateML.NIGCollapse UnivariateML.NIGBessel UnivariateML.NIGExponent

namespace Asymptotics.NIGIGApprox
open NIGDistinctEscape NIGContinuationIGLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h t : ℝ}

def Near (s : IIDSample P (law h t)) (m : EstimatorSequence Ω Param) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ feasible ∧ ∀ p ∈ feasible,
    sampleLogLikelihood s nigLog n ω p ≤
      sampleLogLikelihood s nigLog n ω (m.estimate n ω) + (n : ℝ)⁻¹)}) atTop (𝓝 0)

end Asymptotics.NIGIGApprox
