module

public import Asymptotics.Families.NIGLevyProfileIid
public import Asymptotics.Families.NIGNoiseDecision
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # The two decisions at a Lévy corner of NIG

The exact fitted rate at any consistent base point converges jointly
with the projected regular score and its noise decision. The normalized
sum drives the rate, exponent and gain. The Gaussian driver of the
projection is independent of that sum.

## Deviations

The rate is optimized at the fitted base. Consistency of that base
and high-probability profiling are hypotheses. The noise decision
belongs to the score quadratic. Transferring this decision to the
physical optimizer requires control of the likelihood derivatives.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.NIGLevyDecision
open NIGContinuationIGLaw NIGLevyProfile NIGLevyJoint
open NIGNoiseDecision (inward)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h : ℝ} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "M" => Matrix (Fin d) (Fin d) ℝ

def JointLaw (s : IIDSample P (law h 0)) (hh : 0 < h) (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
    (S : ℝ → V) (J : M) (i : Fin d) : Prop :=
  letI := NIGLevyLaw.probability hh
  TendstoInDistribution (fun n ω ↦
    ((total s n ω,NIGNoiseDecision.report J i (normalizedScore s S n ω)),
      report (data s n ω) (b n ω) (a n ω))) atTop
    (fun z ↦ ((z.1,NIGNoiseDecision.report J i z.2),target h z.1))
    (fun _ ↦ P) ((law h 0).prod (multivariateGaussian 0 J)) ∧
  Tendsto (fun n ↦ P {ω | 0 < inward J i (normalizedScore s S n ω)}) atTop (𝓝 (1/2))

variable (hh : 0 < h) (s : IIDSample P (law h 0)) (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
  (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
  (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
  (hf : Tendsto (fun n ↦ P {ω | ¬ fits (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0))

/-- Append the projected Gaussian decision to a joint limit for
the normalized total, regular score and profile report. -/
theorem joint_of_score {S : ℝ → V} {J : M} (mom : ScoreMoments (law h 0) S J) (i : Fin d)
    (hl : letI := NIGLevyLaw.probability hh
      TendstoInDistribution (fun n ω ↦ ((total s n ω, normalizedScore s S n ω),
        report (data s n ω) (b n ω) (a n ω))) atTop (fun z ↦ (z, target h z.1))
        (fun _ ↦ P) ((law h 0).prod (multivariateGaussian 0 J))) :
    JointLaw s hh b a S J i := by
  let _ := NIGLevyLaw.probability hh
  refine ⟨?_,NIGNoiseDecision.probability s mom i⟩
  let f := fun z : (ℝ × V) × ℝ × ℝ × ℝ × ℝ ↦
    ((z.1.1,NIGNoiseDecision.report J i z.1.2),z.2)
  have hm : Measurable f := (measurable_fst.fst.prodMk
    ((NIGNoiseDecision.measurable_report J i).comp measurable_fst.snd)).prodMk measurable_snd
  apply hl.comp_of_ae_continuousAt_eval hm
  filter_upwards [Measure.quasiMeasurePreserving_snd.ae (NIGNoiseDecision.signs s mom i).1]
    with z hz
  exact (continuousAt_fst.fst.prodMk
    ((NIGNoiseDecision.continuousAt_report i hz).comp
      (x := (z,target h z.1))
      (f := fun x : (ℝ × V) × ℝ × ℝ × ℝ × ℝ ↦ x.1.2) continuousAt_fst.snd)).prodMk
      continuousAt_snd

include hb hbm ham hf

theorem joint {S : ℝ → V} {J : M} (mom : ScoreMoments (law h 0) S J) (i : Fin d) :
    JointLaw s hh b a S J i :=
  joint_of_score hh s b a mom i (score_joint hh s mom b a hb hbm ham hf)

open NIGLevyScore in
theorem free : JointLaw s hh b a (score h) (information h) 2 :=
  joint hh s b a hb hbm ham hf (scoreMoments hh) 2

open NIGLevyScore in
theorem held : JointLaw s hh b a (heldScore h) (heldInformation h) 1 :=
  joint hh s b a hb hbm ham hf (held_scoreMoments hh) 1

end Asymptotics.NIGLevyDecision
