module

public import Asymptotics.Families.HuberCoreFit
public import Asymptotics.Families.HuberFaceScore
public import Asymptotics.Families.HuberRarePath
import all Asymptotics.Families.HuberEndpointConsistency

set_option linter.style.header false

/-! # The Laplace core and the independent nuisance scores

Away from the join the bump vanishes eventually, leaving only the
normalizing constant, which is quadratic in the width.

## Deviations

The observations are standardized at truth. The cutoff search is
restricted to a fixed compact window in the transformed coordinate.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open HuberFaceScore
open GB2Cubic (Window Paths lo hi width width_bounds width_lo width_hi width_continuous)
variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open GB2Cubic (step step_limit step_pos step_cube)
attribute [local instance] LeftHuberLaplaceMoments.probability

private theorem small_step :
    Tendsto (fun n : ℕ ↦ sqrt (n:ℝ) * step n ^ 2) atTop (𝓝 0) := by
  have h := (tendsto_nhdsWithin_iff.mp step_limit).1.sqrt
  rw [sqrt_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  have he : (sqrt (n:ℝ) * step n ^ 2) ^ 2 = step n := by
    rw [mul_pow,sq_sqrt (Nat.cast_nonneg _)]
    linear_combination step n * step_cube hn
  exact (congrArg sqrt he).symm.trans (sqrt_sq (by positivity))

theorem rare (hT : 0 < T) (s : Window) :
    RareScore.Rare law (fun n ↦ D T n s) := by
  refine RareScore.of_second (fun n ↦ D_meas hT n s) (fun n ↦ D_two hT n s) ?_
    (J := covariance T s s) (by simpa only [sq] using cross_limit hT s s)
  have hae : ∀ᵐ x ∂law, x ≠ 0 := by
    rw [ae_iff,show {x : ℝ | ¬ x ≠ 0} = {0} by ext; simp]
    exact (withDensity_absolutelyContinuous _ _) (measure_singleton _)
  filter_upwards [hae] with x hx
  rcases (width_bounds hT s).1.eq_or_lt with hz|hs
  · simp [D,← hz]
  have H := small_step.mul ((LeftHuberLaplaceFDD.correction_scaled_mul hs).comp step_limit)
  rw [zero_mul] at H
  have hw : Tendsto (fun n ↦ step n * width T s) atTop (𝓝 0) := by
    simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const (width T s)
  apply H.congr'
  filter_upwards [eventually_gt_atTop 0,hw.eventually (gt_mem_nhds (abs_pos.mpr hx))]
    with n hn h
  simp only [Function.comp_apply,D,contrast,bump,ite_eq_right (not_le.mpr h),sub_zero]
  have := step_pos hn
  field_simp

theorem joint_limit (hT : 0 < T) (s : IIDSample P law) :
    ∃ Q : ProbabilityMeasure Paths, Marginals T Q ∧
      TendstoInDistribution (fun n ω ↦
        (likelihood hT s n ω,normalizedScore s laplaceScore n ω)) atTop
        (Prod.map (fun f : Paths ↦ f + CubicGaussian.penalty T (1/20)) id)
        (fun _ ↦ P) ((Q : Measure Paths).prod (multivariateGaussian 0 laplaceInfo)) := by
  obtain ⟨Q,hm,h⟩ := likelihood_limit hT s
  rw [penalty_eq] at h
  exact ⟨Q,hm,RareScore.vector_path s (rare hT) (fun _ _ _ ↦ rfl) laplaceMoments
    (continuous_id.add continuous_const).measurable h⟩

end
end Asymptotics.HuberCore
end
