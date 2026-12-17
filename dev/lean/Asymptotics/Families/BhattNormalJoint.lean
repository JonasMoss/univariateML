module

public import Asymptotics.Families.BhattNormalJointChart
public import Asymptotics.Families.NormalFaceLimit
public import Asymptotics.Families.NormalFaceApprox

set_option linter.style.header false

/-! # The Bhattacharjee estimator law at a normal truth

The centered and rescaled mean, total SD, fourth power of the half-width
relative to Gaussian SD, exact normal indicator and twice the likelihood
gain are driven by the mean, variance and quartic scores. A single
Gaussian vector gives all five limits simultaneously.

## Deviations

Data are standardized at the true mean and SD. Both the held-mean and
free-mean problems use measurable closed global maximizers. No uniqueness
of the positive-width branch is required.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.BhattNormalJoint
open NormalFaceFit
open Bhatt (Param)
open BhattNormalDecision (center)
open BhattMatchedEight (empirical gain)

local notation "N" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem joint (sample : IIDSample P N) (held : Bool) (e : EstimatorSequence Ω Param)
    (he : Successful sample held e) :
    TendstoInDistribution (output sample held e) atTop (result held 3 (1 / 2700))
      (fun _ ↦ P) EMGNormalMoments.law := by
  refine bhatt_limit sample held _ (output_measurable sample held e) ?_
  refine approximation sample (center held) empirical gain (fun n ω ↦ point (e.estimate n ω))
    (k := 4) (b := 1 / 2700) (by decide) BhattMatchedEight.C_pos (by norm_num) ?_
    (boundedInProbability_of_limit (EMGNormalMoments.quartic_clt sample))
    (fun _ ↦ optimal sample held e he)
  intro n x r δ
  exact BhattMatchedEight.comparison x (by cases held <;> simp [center])

theorem exists_joint (sample : IIDSample P N) (held : Bool) :
    ∃ e : EstimatorSequence Ω Param,
      (∀ n, 2 ≤ n → ∀ᵐ ω ∂P, BhattClosed.win held 0 (data sample n ω) (e.estimate n ω)) ∧
      TendstoInDistribution (output sample held e) atTop (result held 3 (1 / 2700))
        (fun _ ↦ P) EMGNormalMoments.law := by
  obtain ⟨e,he,_⟩ := BhattNormalChart.exists_global_normal sample held
  refine ⟨e,he,joint sample held e (tendsto_const_nhds.congr' ?_)⟩
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (he n hn)).symm

end Asymptotics.BhattNormalJoint
