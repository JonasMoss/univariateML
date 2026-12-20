module

public import Asymptotics.Families.HuberCoreProcess
import all Asymptotics.Families.RateupCompactCusp

set_option linter.style.header false

/-! # Huber likelihood on a compact cube-root window

The mean of the normalized log ratio has a cubic leading term.
Its scalar expansion controls the whole window, including zero.
Adding this continuous drift gives the actual likelihood process.

## Deviations

The Laplace location and effective scale are held fixed at truth.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open LeftHuberLaplaceFDD
open GB2Cubic (Window Paths width step lo hi width_bounds width_continuous step_limit
  step_cube step_pos step_nonneg scaled_width width_lo width_hi width_strict best best_max
  best_measurable outcome outcome_continuous radius radius_pos radius_limit near width_near
  drift_window)
noncomputable section

attribute [local instance] LeftHuberLaplaceMoments.probability

open RateupCompactCusp

def driftPath (T : ℝ) : Paths :=
  ⟨fun s ↦ -(1/40 : ℝ) * width T s ^ 3,
    ((width_continuous T).pow 3).const_mul _⟩

variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def likelihood (hT : 0 < T) (sample : IIDSample P (law))
    (n : ℕ) (ω : Ω) : Paths :=
  ⟨fun s ↦ ∑ i ∈ Finset.range n, D T n s (sample.obs i ω),
    continuous_finsetSum _ fun _ _ ↦ D_cont hT n _⟩

theorem likelihood_limit (hT : 0 < T)
    (sample : IIDSample P (law)) :
    ∃ Q : ProbabilityMeasure Paths, Marginals T Q ∧
      TendstoInDistribution (likelihood hT sample) atTop
        (fun f : Paths ↦ f + driftPath T) (fun _ ↦ P) (Q : Measure Paths) := by
  obtain ⟨Q,hQ,hm⟩ := centered_limit hT sample
  have hd : Tendsto (fun w ↦ (∫ x, contrast w x ∂law)/w^3)
      (𝓝[>] 0) (𝓝 (-(1/40 : ℝ))) := by
    apply drift.congr'
    filter_upwards [self_mem_nhdsWithin] with w hw
    rw [ratio_mean (show 0 < w from hw).le]
  exact ⟨Q,hm,drift_window hT hQ hd (by simp) (d := driftPath T) (fun _ ↦ rfl) fun n ω s ↦ by
    simp [likelihood,centeredPath,D,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_range,nsmul_eq_mul]⟩

omit [IsProbabilityMeasure P] in
/-- In the positive-width part of the window the process is the
ordinary Huber log likelihood gain over the true Laplace law. -/
theorem likelihood_eq (hT : 0 < T) (sample : IIDSample P law) (n : ℕ) (ω : Ω)
    (s : Window) {ε : ℝ} (hε : 0 < ε) (he : ε ^ 2 = step n * width T s) :
    likelihood hT sample n ω s =
      ∑ i ∈ Finset.range n, (HuberRegular.logDensity (sample.obs i ω)
        (WithLp.toLp 2 ![0,ε,ε]) - (-log 2 - |sample.obs i ω|)) := by
  simp only [likelihood,ContinuousMap.coe_mk,D,← he,original_contrast hε]

end
end Asymptotics.HuberCore
end
