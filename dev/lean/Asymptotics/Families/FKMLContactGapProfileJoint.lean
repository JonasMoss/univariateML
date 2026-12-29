module

public import Asymptotics.Families.FKMLContactGapFractionalRoot
public import Asymptotics.Families.FKMLContactRegularOpposite
import all Asymptotics.Edge.Poisson

set_option linter.style.header false

/-! # Independent contact spacing and opposite FKML profile limits, issue #142 -/

public section
noncomputable section
open Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ}

theorem empirical_joint (ht : t ∈ Ioo (1/2:ℝ) 1) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,empiricalRoot s t n w))
      atTop (fun z : PoissonSpace × ℝ ↦ (z.2,poissonRoot (1/t) z.1))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) :=
  accurate_spacing_shift s ht (empirical_meas s ht) (fun _ ↦ empirical_accurate s ht)

theorem reference_joint :
    TendstoInDistribution (fun n w ↦ (spacing s (1/2) n w,reference (rightGaps s 1 (1/2)) n w))
      atTop id (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) :=
  critical_limit s

end Asymptotics.FKMLContact
