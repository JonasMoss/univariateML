module

public import Asymptotics.Families.NIGLevyApproxProfile
public import Asymptotics.Families.NIGLevyDecision

set_option linter.style.header false

/-! # The Lévy tempering decision for near-maximizers

An additive error of 1/n on the total profile likelihood preserves
the limit of the rate, exponent and gain, jointly with the regular
Gaussian projection and its decision. The rate report also includes
the indicator of exact zero.

## Deviations

The fitted base must be consistent. The noise decision concerns
the projected Gaussian score. Exact attainment needs extra work.
-/

public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics
open NIGContinuationIGLaw
open NIGLevyJoint (total)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h : ℝ} {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "M" => Matrix (Fin d) (Fin d) ℝ

namespace NIGLevyProfile

theorem near_joint {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E]
    [SecondCountableTopology E] {Q : Measure E} [IsProbabilityMeasure Q]
    (hh : 0 < h) (s : IIDSample P (law h 0))
    (U : ℕ → Ω → E) (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
    (hlim : letI := NIGLevyLaw.probability hh
      TendstoInDistribution (fun n ω ↦ (total s n ω, U n ω)) atTop id
        (fun _ ↦ P) ((law h 0).prod Q))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
    (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
    (hf : Tendsto (fun n ↦ P {ω | ¬ nearly (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0)) :
    letI := NIGLevyLaw.probability hh
    TendstoInDistribution (fun n ω ↦ ((total s n ω, U n ω), report (data s n ω) (b n ω) (a n ω)))
      atTop (fun z : ℝ × E ↦ (z, target h z.1)) (fun _ ↦ P) ((law h 0).prod Q) :=
  joint_of_report_limit hh nearly (fun ht hu hs hb hf ↦ near_limit hh ht hu hs hb hf)
    s U b a hlim hb hbm ham hf

theorem near_score_joint (hh : 0 < h) (s : IIDSample P (law h 0))
    {S : ℝ → V} {J : M} (mom : ScoreMoments (law h 0) S J) (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ)
    (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
    (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
    (hf : Tendsto (fun n ↦ P {ω | ¬ nearly (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0)) :
    letI := NIGLevyLaw.probability hh
    TendstoInDistribution (fun n ω ↦ ((total s n ω, normalizedScore s S n ω),
      report (data s n ω) (b n ω) (a n ω))) atTop (fun z ↦ (z, target h z.1))
      (fun _ ↦ P) ((law h 0).prod (multivariateGaussian 0 J)) :=
  near_joint hh s (normalizedScore s S) b a (NIGLevyJoint.joint hh s mom) hb hbm ham hf

end NIGLevyProfile

open NIGLevyProfile in
theorem NIGLevyDecision.near_joint (hh : 0 < h) (s : IIDSample P (law h 0))
    (b : ℕ → Ω → Base) (a : ℕ → Ω → ℝ) (hb : TendstoInMeasure P b atTop (fun _ ↦ (h, 0, 0)))
    (hbm : ∀ n, AEMeasurable (b n) P) (ham : ∀ n, AEMeasurable (a n) P)
    (hf : Tendsto (fun n ↦ P {ω | ¬ nearly (data s n ω) (b n ω) (a n ω)}) atTop (𝓝 0))
    {S : ℝ → V} {J : M} (mom : ScoreMoments (law h 0) S J) (i : Fin d) :
    NIGLevyDecision.JointLaw s hh b a S J i :=
  NIGLevyDecision.joint_of_score hh s b a mom i (near_score_joint hh s mom b a hb hbm ham hf)

end Asymptotics
