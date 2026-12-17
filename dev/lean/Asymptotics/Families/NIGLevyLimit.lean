module

public import Asymptotics.Families.NIGLevyModel
public import Asymptotics.Families.NIGLevyDecision

set_option linter.style.header false

/-! # Joint target for the physical NIG fit at a Lévy corner

Keep both drivers in the limit. The regular base and the observed
noise decision are coupled through the Gaussian score. The rate
report depends only on the independent normalized total.

## Deviations

The threshold is centered at zero in right-oriented data.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGLevyProfile NIGLevyJoint
open NIGNoiseDecision (inward fit)

noncomputable def baseShift (h : ℝ) (b : Base) : V :=
  WithLp.toLp 2 ![b.1-h,b.2.1,b.2.2]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h : ℝ} {held : Bool} {d : ℕ}

open Classical in
def Limit (hh : 0 < h) (g : Geometry held h d) (s : IIDSample P (law h 0))
    (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ) (A : ℕ → Ω → Prop) : Prop :=
  letI := NIGLevyLaw.probability hh
  TendstoInDistribution (fun n ω ↦
    ((total s n ω, normalizedScore s g.S n ω),
      (√(n:ℝ) • baseShift h (b n ω), if A n ω then (1 : ℝ) else 0),
      report (data s n ω) (b n ω) (a n ω))) atTop
    (fun z ↦ (z, (g.lift (fit g.J g.i z.2), if 0 < inward g.J g.i z.2 then (1 : ℝ) else 0),
      target h z.1)) (fun _ ↦ P) ((law h 0).prod (multivariateGaussian 0 g.J))

end Asymptotics.NIGLevyExpansion
