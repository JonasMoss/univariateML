module

public import Asymptotics.Families.CountTiltRegular

set_option linter.style.header false

/-! # Transporting consistency to a chart of count parameters

## Deviations

The chart must have a left inverse continuous at the truth. Consistency
on the restricted image is supplied by the family theorem.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.CountTilt

noncomputable section

variable {Ω Θ : Type*} [MeasurableSpace Ω] [NormedAddCommGroup Θ]
    [MeasurableSpace Θ] {P : Measure Ω}
    {ν : Measure ℕ} {sample : IIDSample P ν} {d : ℕ}

theorem chart_consistent {ℓ : ℕ → Θ → ℝ} {D : Set Θ}
    {x : Θ} (hx : x ∈ D)
    (hc : ∀ S : Set Θ, S ⊆ D → x ∈ S → ∀ m : EstimatorSequence Ω Θ,
      MaximizesInProbability sample ℓ S m → Consistent P m.estimate x)
    {f : V d → Θ} {g : Θ → V d} (hf : Measurable f) (hg : ContinuousAt g x)
    (hfx : f (g x) = x) (hgf : Function.LeftInverse g f)
    (m : EstimatorSequence Ω (V d))
    (hm : MaximizesInProbability sample (fun k z ↦ ℓ k (f z)) (f ⁻¹' D) m) :
    Consistent P m.estimate (g x) := by
  let m' : EstimatorSequence Ω Θ :=
    ⟨fun n ω ↦ f (m.estimate n ω),fun n ↦ hf.comp (m.measurable_estimate n)⟩
  have h' : MaximizesInProbability sample ℓ (D ∩ range f) m' := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro ω
    exact fun hn h ↦ hn ⟨⟨h.1,⟨_,rfl⟩⟩,by
      rintro _ ⟨hy,⟨z,rfl⟩⟩
      exact h.2 (show z ∈ f ⁻¹' D from hy)⟩
  have hall := hc (D ∩ range f) inter_subset_left ⟨hx,⟨_,hfx⟩⟩ m' h'
  rw [Consistent,tendstoInMeasure_iff_dist] at hall ⊢
  intro ε hε
  obtain ⟨δ,hδ,hd⟩ := Metric.continuousAt_iff.mp hg ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hall δ hδ)
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro ω hω
  change δ ≤ dist (m'.estimate n ω) x
  apply le_of_not_gt
  intro h
  have h1 := hd h
  change dist (g (f (m.estimate n ω))) (g x) < ε at h1
  rw [hgf _] at h1
  exact (not_le.mpr h1) hω

end
end Asymptotics.CountTilt
end
