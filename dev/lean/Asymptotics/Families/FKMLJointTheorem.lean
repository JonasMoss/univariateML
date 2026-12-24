module

public import Asymptotics.Families.FKMLJointMovement
public import Asymptotics.Families.FKMLJointUniform
public import Asymptotics.Families.FKMLJointPopulation
public import Asymptotics.Families.FKMLJointGainTight

set_option linter.style.header false

/-!
# Joint fractional FKML maximum likelihood theorem

The two rescaled endpoints and the Gaussian vector of rescaled shape errors
converge jointly to three independent blocks. The optimized log likelihood
gain admits an additive expansion at the same fit.

## Deviations
The sample is in true left gap units and both shapes are strictly between
one half and one. The gain expansion retains the two optimized sample power
likelihoods. It does not assert weak convergence of the gain.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
namespace Asymptotics.FKMLJoint

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem score_expansion (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) : ScoreExpansion s t r Q :=
  expansion s ht hr hm h (mixed_bound ht hr)
    (hessian_control s ht hr (fun ha hb hp _ hv ↦ bounds.H_le ha hb hp hv) (mean_info ht hr))

/-- First-order representation on the original sample, for every maximizing selection. -/
theorem asymptotic_linearity (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    TendstoInMeasure P (fun n w ↦ fluctuation t r Q n w -
      normalizedScore s (influence t r) n w) atTop (fun _ ↦ 0) :=
  linearize s ht hr (expansion_at_fit ht hr h (score_expansion s ht hr hm h))

def GainExpansion (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (Q : ℕ → Ω → Chart) : Prop :=
  Tendsto (fun i ↦ totalGain s t r i.1 i.2 (toChart t r (Q i.1 i.2)) -
    (quadratic t r (fluctuation t r Q i.1 i.2) + oracleGain s ht hr i.1 i.2))
      (highProbability P) (𝓝 0)

theorem mle (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    JointLimit t r P Q (fluctuation t r Q) ∧ GainExpansion s ht hr Q := by
  have he := score_expansion s ht hr hm h
  exact ⟨global_joint ht hr hm h he, global_gain ht hr hm h he⟩

/-- The optimized gain is bounded in probability without any extra rate hypotheses. -/
theorem mle_gain_tight (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    BoundedInProbability P (fun n w ↦ totalGain s t r n w (toChart t r (Q n w))) :=
  gain_tight s ht hr hm h (score_expansion s ht hr hm h)

theorem exists_mle (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac) :
    ∃ m : EstimatorSequence Ω Chart,
      (∀ᵐ w ∂P, ∀ n ≥ 3, m.estimate n w ∈ domain ∧
        IsMaxOn (extendedTotal (leftGaps s t r) logE n w) domain (m.estimate n w)) ∧
      Consistent P m.estimate (trueParam t r) ∧
      JointLimit t r P m.estimate (fluctuation t r m.estimate) ∧
      GainExpansion s ht hr m.estimate := by
  obtain ⟨m,ha,h,hc,_⟩ := exists_global_mle s ht hr
  exact ⟨m,ha,hc,mle s ht hr (fun n ↦ (m.measurable_estimate n).aemeasurable) h⟩

end Asymptotics.FKMLJoint
