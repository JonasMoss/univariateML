module

public import Asymptotics.Families.NIGIGApproxExist
import Mathlib.Tactic

set_option linter.style.header false

/-! # Transport of approximate NIG fits to either IG orientation

Transform an observation to its signed distance from the true threshold.
Reflection reverses the tilt and location while preserving both positive
parameters. The likelihood of every trial is unchanged, so near optimality
in the ordinary finite family is equivalent in the two coordinate systems.

## Deviations

Only translation and reflection are used. The threshold and sign are
fixed and do not depend on the observations.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse

namespace Asymptotics.NIGIGOrientation
open NIGDistinctEscape NIGContinuationIGLaw NIGIGApprox

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {ε μ h t : ℝ}

noncomputable def rawLaw (ε μ h t : ℝ) :=
  (law h t).map (fun y ↦ μ + ε*y)

theorem rawLaw_hasLaw (he : ε = 1 ∨ ε = -1) (μ h t : ℝ) :
    HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h t) (rawLaw ε μ h t) := by
  refine ⟨by fun_prop, ?_⟩
  rw [rawLaw,Measure.map_map (by fun_prop) (by fun_prop)]
  have hi : (fun x : ℝ ↦ ε * (x - μ)) ∘ (fun y ↦ μ + ε*y) = id := by
    funext y
    rcases he with rfl | rfl <;> simp
  rw [hi,Measure.map_id]

noncomputable def sample (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h t) ν)
    (s : IIDSample P ν) : IIDSample P (law h t) where
  obs i ω := ε * (s.obs i ω - μ)
  independent := s.independent.comp (fun _ x ↦ ε * (x - μ)) (fun _ ↦ by fun_prop)
  law i := hl.comp (s.law i)

noncomputable def orient (ε μ : ℝ) (p : Param) : Param :=
  (p.1, ε*p.2.1, p.2.2.1, ε*(p.2.2.2-μ))

noncomputable def restore (ε μ : ℝ) (p : Param) : Param :=
  (p.1, ε*p.2.1, p.2.2.1, μ+ε*p.2.2.2)

theorem orient_restore (he : ε = 1 ∨ ε = -1) (μ : ℝ) (p : Param) :
    orient ε μ (restore ε μ p) = p := by
  rcases he with rfl | rfl <;> simp [orient,restore]

theorem restore_orient (he : ε = 1 ∨ ε = -1) (μ : ℝ) (p : Param) :
    restore ε μ (orient ε μ p) = p := by
  rcases he with rfl | rfl <;> simp [orient,restore]

theorem feasible_iff (he : ε = 1 ∨ ε = -1) (μ : ℝ) (p : Param) :
    orient ε μ p ∈ feasible ↔ p ∈ feasible := by
  rcases he with rfl | rfl <;> simp [orient,feasible]

theorem log_eq (he : ε = 1 ∨ ε = -1) (μ x : ℝ) (p : Param) :
    nigLog (ε * (x - μ)) (orient ε μ p) = nigLog x p := by
  simp only [nigLog,observationDensity,orient,←mul_sub,sub_sub_sub_cancel_right]
  rcases he with rfl | rfl <;> simp only [one_mul,neg_one_mul,density_reflect]

noncomputable def estimate (ε μ : ℝ) (m : EstimatorSequence Ω Param) :
    EstimatorSequence Ω Param :=
  ⟨fun n ω ↦ orient ε μ (m.estimate n ω),fun n ↦
    (show Measurable (orient ε μ) by unfold orient; fun_prop).comp (m.measurable_estimate n)⟩

noncomputable def restoreEstimate (ε μ : ℝ) (m : EstimatorSequence Ω Param) :
    EstimatorSequence Ω Param :=
  ⟨fun n ω ↦ restore ε μ (m.estimate n ω),fun n ↦
    (show Measurable (restore ε μ) by unfold restore; fun_prop).comp (m.measurable_estimate n)⟩

theorem estimate_restore (he : ε = 1 ∨ ε = -1) (μ : ℝ) (m : EstimatorSequence Ω Param) :
    estimate ε μ (restoreEstimate ε μ m) = m := by
  cases m with
  | mk f hf =>
    simp only [estimate,restoreEstimate,orient_restore he]

def RawNear (s : IIDSample P ν) (m : EstimatorSequence Ω Param) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ feasible ∧ ∀ p ∈ feasible,
    sampleLogLikelihood s nigLog n ω p ≤
      sampleLogLikelihood s nigLog n ω (m.estimate n ω) + (n : ℝ)⁻¹)}) atTop (𝓝 0)

variable (he : ε = 1 ∨ ε = -1)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h t) ν) (s : IIDSample P ν)
include he

theorem likelihood_eq (n : ℕ) (ω : Ω) (p : Param) :
    sampleLogLikelihood (sample hl s) nigLog n ω (orient ε μ p) =
      sampleLogLikelihood s nigLog n ω p := by
  simp only [sampleLogLikelihood,sample,log_eq he]

theorem near_iff (m : EstimatorSequence Ω Param) :
    Near (sample hl s) (estimate ε μ m) ↔ RawNear s m := by
  have ht (n : ℕ) (ω : Ω) : (∀ p ∈ feasible,
      sampleLogLikelihood (sample hl s) nigLog n ω p ≤
        sampleLogLikelihood s nigLog n ω (m.estimate n ω) + (n : ℝ)⁻¹) ↔
      ∀ p ∈ feasible, sampleLogLikelihood s nigLog n ω p ≤
        sampleLogLikelihood s nigLog n ω (m.estimate n ω) + (n : ℝ)⁻¹ := by
    constructor
    · intro H p hp
      rw [← likelihood_eq he hl s n ω p]
      exact H _ ((feasible_iff he μ p).mpr hp)
    · intro H p hp
      rw [← orient_restore he μ p,likelihood_eq he hl s]
      apply H
      rwa [← feasible_iff he μ,orient_restore he]
  simp only [Near,estimate,feasible_iff he,likelihood_eq he hl s,ht,RawNear]

theorem restore_near (m : EstimatorSequence Ω Param) (hm : Near (sample hl s) m) :
    RawNear s (restoreEstimate ε μ m) := by
  rwa [← near_iff he hl s,estimate_restore he]

include hl
theorem exists_near [IsProbabilityMeasure P] :
    ∃ m : EstimatorSequence Ω Param, RawNear s m := by
  obtain ⟨m,hm⟩ := NIGIGApprox.exists_near (sample hl s)
  exact ⟨_,restore_near he hl s m hm⟩

end Asymptotics.NIGIGOrientation
