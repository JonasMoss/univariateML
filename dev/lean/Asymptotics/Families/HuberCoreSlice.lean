module

public import Asymptotics.Families.HuberCoreProfile
public import Asymptotics.Families.HuberJointExpansion
import all UnivariateML.Family.Huber

set_option linter.style.header false

/-! # Convex loss on each slice of the Huber core window

Fixing a positive squared cutoff leaves a location-scale model whose
loss is the Huber loss after a linear rescaling of the residual.
At zero width use the Laplace loss. Terms independent of the nuisance
parameters cancel in the comparison at fixed width.

## Deviations

The location and effective scale use standardized Laplace coordinates.
These are deterministic identities, with no restriction on sample size.
-/

@[expose] public section
open Real Set Filter MeasureTheory
namespace Asymptotics.HuberCore
open HuberFaceScore HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open GB2Cubic (Window lo scaled_width)
open UnivariateML.Huber (rho convex_rho)
noncomputable section

variable {T : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem slice_loss {a : ℝ} (ha : 0 ≤ a) :
    ∃ g : ℝ → ℝ, ConvexOn ℝ univ g ∧ ∃ c : ℝ, ∀ z, contrast a z = |z| - g z + c := by
  rcases ha.eq_or_lt with rfl | ha
  · exact ⟨NonSmooth.Laplace.loss, NonSmooth.Laplace.convex_loss, log 2,
      fun z ↦ by simp [NonSmooth.Laplace.loss]⟩
  have hp := sqrt_pos.mpr ha
  refine ⟨fun z ↦ rho (sqrt a) (z / sqrt a), ⟨convex_univ, ?_⟩, correction a - a/2, ?_⟩
  · intro x _ y _ u v hu hv huv
    have h := (convex_rho hp.le).2 (mem_univ (x / sqrt a)) (mem_univ (y / sqrt a)) hu hv huv
    simp only [smul_eq_mul] at h ⊢
    rwa [add_div,mul_div_assoc,mul_div_assoc]
  · intro z
    have h := loss_window_identity hp z
    rw [sq_sqrt ha.le] at h
    simp only [contrast,h]
    ring

theorem slice (hT : 0 < T) (s : IIDSample P law) :
    ∀ᶠ n in atTop, ∀ t : Window, ∃ g : ℝ → ℝ, ConvexOn ℝ univ g ∧
      ∀ (ω : Ω) (m σ : ℝ), 0 < σ →
        jointLog T n (fun i ↦ s.obs i ω) t (m,σ) - jointLog T n (fun i ↦ s.obs i ω) t (0,1) =
          sharpGain g s n ω m σ := by
  refine Eventually.of_forall fun n t ↦ ?_
  obtain ⟨g,hg,c,h⟩ := slice_loss (scaled_width hT n t)
  refine ⟨g,hg,?_⟩
  intro ω m σ _
  rw [jointLog,jointLog,sharpGain,← Finset.sum_sub_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  simp only [D,h,log_one,sub_zero,div_one]
  ring

theorem joint_diff (hT : 0 < T) (s : IIDSample P law) (n : ℕ) (ω : Ω)
    (m σ : ℝ) (t : Window) :
    jointLog T n (fun i ↦ s.obs i ω) t (m,σ) - jointLog T n (fun i ↦ s.obs i ω) lo (0,1) =
      jointGain hT s n ω m σ t := by
  rw [jointLog_sharp,jointLog,jointGain,sharpGain,refitted,ContinuousMap.coe_mk,
    ← Finset.sum_sub_distrib,← Finset.sum_add_distrib]
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  simp only [NonSmooth.Laplace.loss,log_one,sub_zero,div_one]
  ring

end
end Asymptotics.HuberCore
end
