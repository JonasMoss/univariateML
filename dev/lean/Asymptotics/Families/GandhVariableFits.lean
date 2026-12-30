module

public import Asymptotics.Families.GandhVariableZero
public import Asymptotics.Families.GandhLocationSkew
public import Asymptotics.Families.GandhScaleSkewConsistency

/-!
# Pointwise laws for fitting Tukey skew with median or scale

The two positive-tail consistency theorems discharge the remaining
hypotheses of the coordinate central limit theorem. The parameters
are in the original median, scale, tail and skew coordinates.

## Deviations

The tail must be positive for these two fits. These results do not
assert that an optimizer returns a global maximum.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhSkew

namespace Asymptotics.GandhVariable

noncomputable section

variable {p : P4} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem median_skew (hp : p ∈ domain) (ht : 0 < p.1.2) (s : IIDSample P (ν p))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (GandhLocationSkew.restrict p) m) :
    GaussianFit s medianSkew m :=
  median_skew_limit hp ht s m hm (GandhLocationSkew.consistent hp s ht m hm)

theorem scale_skew (hp : p ∈ domain) (ht : 0 < p.1.2) (s : IIDSample P (ν p))
    (m : EstimatorSequence Ω P4)
    (hm : StrongCriterion.Maximizes s likelihood (GandhScaleSkew.allowed p) m) :
    GaussianFit s scaleSkew m :=
  scale_skew_limit hp ht s m hm (GandhScaleSkew.consistent hp ht s m hm)
end
end Asymptotics.GandhVariable
end
