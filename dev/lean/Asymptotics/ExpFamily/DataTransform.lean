module

public import Asymptotics.Basic.Model

set_option linter.style.header false

/-! # Parameter-independent transformations of observations -/

public section

open Set MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.IIDSample

variable {Ω X Y Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [MeasurableSpace Y] {P : Measure Ω} {ν : Measure X}

/-- Apply a measurable map to every observation of an IID sample. -/
@[expose] noncomputable def mapObservations (sample : IIDSample P ν) {e : X → Y}
    (he : Measurable e) : IIDSample P (ν.map e) where
  obs i := e ∘ sample.obs i
  independent := sample.independent.comp (fun _ ↦ e) (fun _ ↦ he)
  law i := (show HasLaw e (ν.map e) ν from ⟨he.aemeasurable, rfl⟩).comp (sample.law i)

/-- The transported density against the transported base measure is composition
with the inverse data map. -/
theorem map_withDensity_equiv (e : X ≃ᵐ Y) {f : X → ℝ≥0∞} (hf : Measurable f) :
    (ν.withDensity f).map e = (ν.map e).withDensity (f ∘ e.symm) := by
  apply Measure.ext
  intro s hs
  rw [Measure.map_apply e.measurable hs, withDensity_apply _ (e.measurable hs),
    withDensity_apply _ hs, setLIntegral_map hs (hf.comp e.symm.measurable) e.measurable]
  simp

/-- A measurable bijection of observations preserves the argmax set. The
additional term is the log of a parameter-independent density factor. -/
theorem isMaxOn_mapObservations_iff (sample : IIDSample P ν) (e : X ≃ᵐ Y)
    {L : X → Θ → ℝ} {K : Y → Θ → ℝ} {D : Set Θ} {c : Y → ℝ}
    (hK : ∀ x θ, θ ∈ D → K (e x) θ = L x θ + c (e x))
    (n : ℕ) (ω : Ω) {θ : Θ} (hθ : θ ∈ D) :
    IsMaxOn (sampleLogLikelihood (sample.mapObservations e.measurable) K n ω) D θ ↔
      IsMaxOn (sampleLogLikelihood sample L n ω) D θ := by
  have he (t : Θ) (ht : t ∈ D) :
      sampleLogLikelihood (sample.mapObservations e.measurable) K n ω t =
        sampleLogLikelihood sample L n ω t + ∑ i ∈ Finset.range n, c (e (sample.obs i ω)) := by
    simp only [sampleLogLikelihood, mapObservations, Function.comp_apply,
      hK _ _ ht, Finset.sum_add_distrib]
  rw [isMaxOn_iff, isMaxOn_iff]
  apply forall_congr'
  intro t
  apply forall_congr'
  intro ht
  rw [he θ hθ, he t ht, add_le_add_iff_right]

/-- Maximization with probability tending to one is invariant under a
parameter-independent measurable change of observations. -/
theorem maximizesInProbability_mapObservations_iff [MeasurableSpace Θ]
    (sample : IIDSample P ν) (e : X ≃ᵐ Y)
    {L : X → Θ → ℝ} {K : Y → Θ → ℝ} {D : Set Θ} {c : Y → ℝ}
    (hK : ∀ x θ, θ ∈ D → K (e x) θ = L x θ + c (e x))
    (m : EstimatorSequence Ω Θ) :
    MaximizesInProbability (sample.mapObservations e.measurable) K D m ↔
      MaximizesInProbability sample L D m := by
  have he (n : ℕ) (ω : Ω) : (m.estimate n ω ∈ D ∧
        IsMaxOn (sampleLogLikelihood (sample.mapObservations e.measurable) K n ω) D
          (m.estimate n ω)) ↔
      (m.estimate n ω ∈ D ∧
        IsMaxOn (sampleLogLikelihood sample L n ω) D (m.estimate n ω)) :=
    and_congr_right fun h ↦ sample.isMaxOn_mapObservations_iff e hK n ω h
  unfold MaximizesInProbability
  simp only [he]

end Asymptotics.IIDSample

end
