module

public import Asymptotics.Families.NIGIGGain
public import Asymptotics.Families.NIGIGOrientation
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global finite NIG near fits at translated or reflected IG truth

The estimator is defined on the raw observations. The true threshold
and orientation enter only the report and the score. The likelihood
supremum is taken over the full ordinary four-parameter family.

## Deviations

The accuracy requirement is additive 1/n on the total log likelihood,
with probability tending to one. No exact closure selection or
attainment probability is asserted. The comparison is against truth.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGOrientation
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGScoreMoments

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {ε μ h t : ℝ}
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)

theorem sup_eq (he : ε = 1 ∨ ε = -1) (μ : ℝ) {n : ℕ} (y : Fin n → ℝ) :
    NIGIGApprox.supLog (fun i ↦ ε * (y i - μ)) = NIGIGApprox.supLog y := by
  apply congrArg sSup
  have e (p : Param) : finLogLikelihood nigLog (fun i ↦ ε * (y i - μ)) (orient ε μ p) =
      finLogLikelihood nigLog y p := by simp only [finLogLikelihood,log_eq he]
  ext a
  constructor
  · rintro ⟨p,hp,rfl⟩
    refine ⟨restore ε μ p,?_,?_⟩
    · rwa [← feasible_iff he μ,orient_restore he]
    · rw [← e,orient_restore he]
  · rintro ⟨p,hp,rfl⟩
    exact ⟨_,(feasible_iff he μ p).mpr hp,e p⟩

/-- Scaled errors in shape, rate, oriented threshold and inverse alpha. -/
noncomputable def errors (ε μ h t : ℝ) (n : ℕ) (p : Param) : V :=
  √(n:ℝ) • WithLp.toLp 2
    ![p.1*p.2.2.1^2-h, p.1-|p.2.1|-t, ε*(p.2.2.2-μ), p.1⁻¹]

theorem errors_eq (he : ε = 1 ∨ ε = -1) (μ h t : ℝ) (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) :
    errors ε μ h t n (m.estimate n ω) = NIGIGApprox.scaled h t (estimate ε μ m) n ω := by
  rcases he with rfl | rfl <;>
    simp [errors,NIGIGApprox.scaled,NIGIGApprox.shift,NIGSecondIGTrace.chart,estimate,orient]

variable (he : ε = 1 ∨ ε = -1) (hh : 0 < h) (ht : 0 < t)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h t) ν) (s : IIDSample P ν)

def Limit (m : EstimatorSequence Ω Param) : Prop :=
  TendstoInDistribution (fun n ω ↦ (normalizedScore (sample hl s) (score h t) n ω,
    errors ε μ h t n (m.estimate n ω), 2 * (NIGIGApprox.supLog (fun i : Fin n ↦ s.obs i ω) -
      NIGIGExpansion.base (sample hl s) n ω))) atTop
    (fun z ↦ let v := NIGNoiseDecision.fit (information h t) 3 z
      (z,v,-2 * Face.criterion (op (information h t)) z v))
    (fun _ ↦ P) (multivariateGaussian 0 (information h t))

include he hh ht

theorem global (m : EstimatorSequence Ω Param) (hm : RawNear s m) : Limit hl s m := by
  have e (n : ℕ) (ω : Ω) : NIGIGApprox.gain (sample hl s) n ω =
      NIGIGApprox.supLog (fun i : Fin n ↦ s.obs i ω) - NIGIGExpansion.base (sample hl s) n ω :=
    congrArg (fun v ↦ v - NIGIGExpansion.base (sample hl s) n ω)
      (sup_eq he μ (fun i : Fin n ↦ s.obs i ω))
  have H := NIGIGApprox.joint_gain hh ht (sample hl s) (estimate ε μ m)
    ((near_iff he hl s m).mpr hm)
  simp_rw [e,← errors_eq he] at H
  exact H

theorem existence : ∃ m : EstimatorSequence Ω Param, RawNear s m ∧ Limit hl s m := by
  obtain ⟨m,hm⟩ := exists_near he hl s
  exact ⟨m,hm,global he hh ht hl s m hm⟩

end Asymptotics.NIGIGOrientation
