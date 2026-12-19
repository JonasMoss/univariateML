module

public import Asymptotics.Families.HuberCoreJoint
public import Asymptotics.Families.HuberTailJoint
public import Asymptotics.Families.HuberProfileLimit
public import Asymptotics.Families.HuberCorePlug
public import Asymptotics.Families.HuberCoreProfile
public import Asymptotics.Families.HuberTailProfile

set_option linter.style.header false

/-! # Joint local Huber limits after profiling or plugging in nuisance parameters

At either face the reported cutoff and gain have the same limit after
refitting, independent of the two ordinary scores. The profile subtracts
the optimized face value using the same nuisance search at every cutoff.

## Deviations

The standardized local experiments use a fixed tuning window. Profiling
uses compact sets contained eventually in a bounded root-n box. Plug-in
estimates may instead be bounded in probability on the root-n scale.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open LeftHuberLaplaceMoments HuberLaplaceWindow
attribute [local instance] LeftHuberLaplaceMoments.probability
open HuberFaceScore
variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem profiled_limit (hT : 0 < T) (sample : IIDSample P law)
    {K : ℕ → HuberProfile.Search} (hk : HuberProfile.Local K) :
    CubicGaussian.Report P T (1/20) (covariance T) sqrt
      (profiled hT sample K)
      (normalizedScore sample laplaceScore) (multivariateGaussian 0 laplaceInfo) := by
  obtain ⟨Q,hq,h⟩ := joint_limit hT sample
  exact CubicGaussian.report_transfer (conditions hT) hq hT (by norm_num)
    continuous_sqrt.measurable (fun _ _ ↦ continuous_sqrt.continuousAt) h
    (profiled_meas hT sample K) (profile_error hT sample hk)

theorem plugin_limit (hT : 0 < T) (sample : IIDSample P law)
    {m σ : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (m n) P) (hσ : ∀ n, AEMeasurable (σ n) P)
    (ht : BoundedInProbability P (fun n ω ↦ (sqrt n * m n ω, sqrt n * (σ n ω - 1)))) :
    CubicGaussian.Report P T (1/20) (covariance T) sqrt
      (fun n ω ↦ refitted hT sample n ω (m n ω) (σ n ω))
      (normalizedScore sample laplaceScore) (multivariateGaussian 0 laplaceInfo) := by
  obtain ⟨Q,hq,h⟩ := joint_limit hT sample
  exact CubicGaussian.report_transfer (conditions hT) hq hT (by norm_num)
    continuous_sqrt.measurable (fun _ _ ↦ continuous_sqrt.continuousAt) h
    (fun n ↦ refitted_aemeasurable hT sample n (hm n) (hσ n))
    (refitted_locScale_sub_tendsto hT sample ht)

end
end Asymptotics.HuberCore

namespace Asymptotics.HuberTail
noncomputable section

open LeftHuberNormalMoments LeftHuberNormalExperiment LeftHuberNormalNoise
variable {b : ℕ → ℝ}
open HuberFaceScore
variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem profiled_limit (hb : Base b) (hT : 0 < T) (sample : IIDSample P (gaussianReal 0 1))
    {K : ℕ → HuberProfile.Search} (hk : HuberProfile.Local K) :
    CubicGaussian.Report P T 12 (covariance T) shift
      (profiled hb hT sample K)
      (normalizedScore sample normalScore) (multivariateGaussian 0 normalInfo) := by
  obtain ⟨Q,hq,h⟩ := joint_limit hb hT sample
  exact CubicGaussian.report_transfer (conditions hb hT) hq hT (by norm_num)
    (r := shift) (by unfold shift; fun_prop)
    (fun _ hx ↦ continuousAt_const.mul (continuousAt_log hx.ne')) h
    (profiled_meas hb hT sample K) (profile_error hb hT sample hk)

theorem plugin_limit (hb : Base b) (hT : 0 < T) (sample : IIDSample P (gaussianReal 0 1))
    {m σ : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (m n) P) (hσ : ∀ n, AEMeasurable (σ n) P)
    (ht : BoundedInProbability P (fun n ω ↦ (sqrt n * m n ω, sqrt n * (σ n ω - 1)))) :
    CubicGaussian.Report P T 12 (covariance T) shift
      (fun n ω ↦ refitted hb hT sample n ω (1 / σ n ω) (-m n ω / σ n ω))
      (normalizedScore sample normalScore) (multivariateGaussian 0 normalInfo) := by
  obtain ⟨Q,hq,h⟩ := joint_limit hb hT sample
  exact CubicGaussian.report_transfer (conditions hb hT) hq hT (by norm_num)
    (r := shift) (by unfold shift; fun_prop)
    (fun _ hx ↦ continuousAt_const.mul (continuousAt_log hx.ne')) h
    (fun n ↦ refitted_aemeasurable hb hT sample n (aemeasurable_const.div (hσ n))
      ((hm n).neg.div (hσ n)))
    (refitted_locScale_sub_tendsto hb hT sample ht)

end
end Asymptotics.HuberTail
end
