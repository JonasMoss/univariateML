module

public import Asymptotics.Basic.StrongCriterion
import Mathlib.Tactic

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-!
# From strong likelihood exclusion to measurable global fits

For real observations and a locally closed parameter set the graph of
likelihood comparisons is sigma compact. Strict separation at each
fixed distance gives eventual attainment and measurable selection.

## Deviations

The log likelihood is finite and jointly continuous on the fitting
set. For a continuous product with moving support use StrongCriterion.
-/

@[expose] public section

open Set Filter Topology MeasureTheory
open Asymptotics.SigmaCompactSelection

namespace Asymptotics.StrongFit

noncomputable section

variable {V : Type*} [NormedAddCommGroup V] [ProperSpace V] [MeasurableSpace V]
  [BorelSpace V] [SecondCountableTopology V]
  {p : V} {U S : Set V} {L : ℝ → V → ℝ} {n : ℕ}

structure Model (U S : Set V) (L : ℝ → V → ℝ) : Prop where
  opened : IsOpen U
  closed : IsClosed S
  joint : ContinuousOn (Function.uncurry L) (univ ×ˢ (U ∩ S))

variable (h : Model U S L)

def criterion (L : ℝ → V → ℝ) (n : ℕ) (x : Fin n → ℝ) := finLogLikelihood L x

include h in
theorem joint (n : ℕ) :
    ContinuousOn (fun z : (Fin n → ℝ) × V ↦ finLogLikelihood L z.1 z.2)
      (univ ×ˢ (U ∩ S)) := by
  apply continuousOn_finsetSum
  intro i _
  exact h.joint.comp (f := fun z : (Fin n → ℝ) × V ↦ (z.1 i,z.2))
    (by fun_prop) fun _ hz ↦ ⟨trivial,hz.2⟩

include h in
theorem general : StrongCriterion.Model U S (criterion L) :=
  ⟨h.opened,h.closed,joint h⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ}

def Exclusion (s : IIDSample P ν) (L : ℝ → V → ℝ) (D : Set V) (p : V) : Prop :=
  ∀ ε > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ D, ε ≤ dist q p →
    sampleLogLikelihood s L n ω q < sampleLogLikelihood s L n ω p

def data (s : IIDSample P ν) (n : ℕ) (ω : Ω) : Fin n → ℝ := fun i ↦ s.obs i ω

omit [IsProbabilityMeasure P] in
theorem sample_eq (s : IIDSample P ν) (n : ℕ) (ω : Ω) :
    sampleLogLikelihood s L n ω = finLogLikelihood L (data s n ω) :=
  funext (sampleLogLikelihood_eq_fin s L n ω)

theorem exclude (s : IIDSample P ν) (ha : Exclusion s L (U ∩ S) p) :
    StrongCriterion.Exclusion s (criterion L) (U ∩ S) p := by
  intro ε he
  filter_upwards [ha ε he] with ω hω
  filter_upwards [hω] with n hn
  rw [sample_eq] at hn
  exact hn

theorem maximizes (s : IIDSample P ν) (m : EstimatorSequence Ω V) :
    MaximizesInProbability s L (U ∩ S) m ↔
    StrongCriterion.Maximizes s (criterion L) (U ∩ S) m := by
  unfold MaximizesInProbability StrongCriterion.Maximizes
  simp_rw [sample_eq]
  rfl

include h in
theorem consistent (hp : p ∈ U ∩ S) (s : IIDSample P ν)
    (ha : Exclusion s L (U ∩ S) p) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L (U ∩ S) m) :
    Consistent P m.estimate p := by
  exact StrongCriterion.consistent (general h) hp s (exclude s ha) m ((maximizes s m).mp hm)

include h in
theorem eventual_fit (hp : p ∈ U ∩ S) (s : IIDSample P ν)
    (ha : Exclusion s L (U ∩ S) p) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ q ∈ U ∩ S,
      IsMaxOn (sampleLogLikelihood s L n ω) (U ∩ S) q := by
  simp_rw [sample_eq]
  exact StrongCriterion.eventual_fit (general h) hp s (exclude s ha)

theorem strong (s : IIDSample P ν) (ha : Exclusion s L (U ∩ S) p) :
    ∀ᵐ ω ∂P, ∀ q : ℕ → V, (∀ᶠ n in atTop, q n ∈ U ∩ S ∧
      sampleLogLikelihood s L n ω p ≤ sampleLogLikelihood s L n ω (q n)) →
      Tendsto q atTop (𝓝 p) := by
  simp_rw [sample_eq]
  exact StrongCriterion.strong s (exclude s ha)

include h in
theorem selection (hp : p ∈ U ∩ S) (s : IIDSample P ν)
    (ha : Exclusion s L (U ∩ S) p) :
    ∃ m : EstimatorSequence Ω V,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ U ∩ S ∧
        IsMaxOn (sampleLogLikelihood s L n ω) (U ∩ S) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      MaximizesInProbability s L (U ∩ S) m ∧ Consistent P m.estimate p := by
  simp_rw [sample_eq,maximizes]
  exact StrongCriterion.selection (general h) hp s (exclude s ha)

end
end Asymptotics.StrongFit
end
