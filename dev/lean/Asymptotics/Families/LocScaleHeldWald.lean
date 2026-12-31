module

public import Asymptotics.Families.GQuantileWald
public import Asymptotics.Held.CoordinateGeneral

set_option linter.style.header false

/-!
# Coordinate holds for location-scale likelihoods

A constrained maximum still beats the true point. Comparing on the full
location-scale space then gives consistency of the selected coordinates.

## Deviations

The omitted coordinates must be held at their true values.
-/

@[expose] public section

open Filter Topology MeasureTheory Asymptotics.Held

namespace Asymptotics.GQuantileWald

variable {f : ℝ → ℝ} {C r : ℝ} {p : V} {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin d)

theorem coordinate_consistent (h : Tail f C r) (hl : Law f p ν) (hp : p ∈ D)
    (s : IIDSample P ν) (e : Fin d ↪ Fin 2) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability s
      (fun x z ↦ L f x (chart (includeCoordinates e) p (freeTruth e p) z))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' D) m) :
    Consistent P m.estimate (freeTruth e p) := by
  let g := chart (includeCoordinates e) p (freeTruth e p)
  have hi : Isometry g := chart_isometry _ (includeCoordinates_isometry e) _ _
  have ht : g (freeTruth e p) = p := by simp [g, chart]
  let u : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ g (m.estimate n ω),fun n ↦ hi.continuous.measurable.comp (m.measurable_estimate n)⟩
  have hc : Consistent P u.estimate p := by
    apply consistent_of_competitive h hl hp s u
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro ω hb hg
    apply hb
    refine ⟨hg.1, ?_⟩
    have hmem : freeTruth e p ∈ g ⁻¹' D := show g (freeTruth e p) ∈ D from ht.symm ▸ hp
    have hw : sampleLogLikelihood s (L f) n ω (g (freeTruth e p)) ≤
        sampleLogLikelihood s (L f) n ω (g (m.estimate n ω)) := hg.2 hmem
    rw [ht] at hw
    exact hw
  rw [Consistent, tendstoInMeasure_iff_dist] at hc ⊢
  intro ε hε
  have hh (n : ℕ) (ω : Ω) :
      dist (u.estimate n ω) p = dist (m.estimate n ω) (freeTruth e p) :=
    (congrArg (dist (g (m.estimate n ω))) ht.symm).trans (hi.dist_eq _ _)
  simpa only [hh] using hc ε hε

end Asymptotics.GQuantileWald
end
