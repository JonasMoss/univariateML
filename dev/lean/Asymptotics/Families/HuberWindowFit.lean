module

public import Asymptotics.Families.HuberCoreSlice
public import Asymptotics.Families.HuberTailSlice
public import Asymptotics.Families.HuberWindowGap
public import Asymptotics.Families.HuberCoreJoint
public import Asymptotics.Families.HuberTailJoint

set_option linter.style.header false

/-! # Three free Huber parameters on a fixed cutoff window

For each standardized boundary law, all locations and positive scales
are allowed. The fitted cutoff and gain over the best face converge
jointly with the two fitted nuisance coordinates. The latter have an
independent inverse-information Gaussian limit.

## Deviations

The cutoff lies in a fixed transformed window including the face.
Scale at Laplace truth means effective scale. At the normal face the
shift function assigns zero to the exceptional infinite cutoff.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment
attribute [local instance] LeftHuberLaplaceMoments.probability
open HuberWindow HuberFaceScore
variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem unrestricted_refits (hT : 0 < T)
    (s : IIDSample P law) :
    Controlled s laplaceInfo (normalizedScore s laplaceScore) (jointLog T)
      (likelihood hT s) := by
  refine control (Or.inl rfl) (boundedInProbability_of_limit (laplaceMoments.clt s))
    (fun n ↦ joint_cont hT n fixed) (slice hT s) ?_
  exact uniform_of_expansion (joint_diff hT s)
    (fun _ hr _ he ↦ joint_expansion hT s hr he)

theorem window_fit (hT : 0 < T)
    (s : IIDSample P law) :
    Law s T (1/20) (covariance T) sqrt laplaceInfo (jointLog T)
      (multivariateGaussian 0 laplaceInfo) := by
  obtain ⟨Q,hm,h⟩ := joint_limit hT s
  refine window_law (fun n ↦ joint_cont hT n fixed)
    (unrestricted_refits hT s) ?_ (conditions hT) hT (by norm_num)
    continuous_sqrt.measurable (fun _ _ ↦ continuous_sqrt.continuousAt) hm h
  intro n ω
  simp [likelihood,D]

theorem near_face_gap (hT : 0 < T)
    (s : IIDSample P law) :
    Separated s T (jointLog T) :=
  separate hT (window_fit hT s)

end
end Asymptotics.HuberCore

namespace Asymptotics.HuberTail
noncomputable section
variable {b : ℕ → ℝ}
open HuberWindow HuberFaceScore
variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem unrestricted_refits (hb : Base b) (hT : 0 < T)
    (s : IIDSample P (gaussianReal 0 1)) :
    Controlled s normalInfo (normalizedScore s normalScore) (jointLog hb hT)
      (likelihood hb hT s) := by
  refine control (Or.inr rfl) (boundedInProbability_of_limit (normalMoments.clt s))
    (fun n ↦ joint_cont hb hT n fixed) (slice hb hT s) ?_
  exact uniform_of_expansion (joint_diff hb hT s)
    (fun _ hr _ he ↦ joint_expansion hb hT s hr he)

theorem window_fit (hb : Base b) (hT : 0 < T)
    (s : IIDSample P (gaussianReal 0 1)) :
    Law s T 12 (covariance T) shift normalInfo (jointLog hb hT)
      (multivariateGaussian 0 normalInfo) := by
  obtain ⟨Q,hm,h⟩ := joint_limit hb hT s
  refine window_law (fun n ↦ joint_cont hb hT n fixed)
    (unrestricted_refits hb hT s) ?_ (conditions hb hT) hT (by norm_num)
    (by unfold shift; fun_prop)
    (fun _ hx ↦ continuousAt_const.mul (continuousAt_log hx.ne')) hm h
  exact fun n ω ↦ likelihood_zero hb hT s n ω (GB2Cubic.width_lo T)

theorem near_face_gap (hb : Base b) (hT : 0 < T)
    (s : IIDSample P (gaussianReal 0 1)) :
    Separated s T (jointLog hb hT) :=
  separate hT (window_fit hb hT s)

end
end Asymptotics.HuberTail
end
