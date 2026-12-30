module

public import Asymptotics.Families.LocScaleHeldWald
public import Asymptotics.Families.GQuantileAttainment

set_option linter.style.header false

/-!
# Measurable maximizers on a location-scale coordinate slice

Restrict the finite-sample selection to the closed affine image of the
coordinate chart. Extracting the free coordinates gives the reported fit.

## Deviations

The estimator may take fallback values at sample sizes too small for
attainment. The omitted coordinates have their true values.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Asymptotics.Held

namespace Asymptotics.GQuantileWald

variable {f : ℝ → ℝ} {C r : ℝ} {p : V} {ν : Measure ℝ}
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin d)

theorem coordinate_selection (h : Tail f C r) (hl : Law f p ν) (hp : p ∈ D)
    (s : IIDSample P ν) (e : Fin d ↪ Fin 2) :
    ∃ m : EstimatorSequence Ω F, MaximizesInProbability s
      (fun x z ↦ L f x (chart (includeCoordinates e) p (freeTruth e p) z))
      (chart (includeCoordinates e) p (freeTruth e p) ⁻¹' D) m ∧
      Consistent P m.estimate (freeTruth e p) := by
  let g := chart (includeCoordinates e) p (freeTruth e p)
  have hi : Isometry g := chart_isometry _ (includeCoordinates_isometry e) _ _
  have ht : g (freeTruth e p) = p := by simp [g, chart]
  have hS : IsClosed (range g) := hi.isClosedEmbedding.isClosed_range
  obtain ⟨u,hu,_⟩ := GQuantileAttainment.exists_consistent_on hS hp
    (show p ∈ range g from ⟨_,ht⟩) s h hl
  have hm : Continuous (freeTruth e) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin d ↦ ℝ)).comp
      (continuous_pi fun i ↦ PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) (e i))
  let m : EstimatorSequence Ω F :=
    ⟨fun n ω ↦ freeTruth e (u.estimate n ω),fun n ↦ hm.measurable.comp (u.measurable_estimate n)⟩
  have hfit : MaximizesInProbability s (fun x z ↦ L f x (g z)) (g ⁻¹' D) m := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hu
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro ω hb hg
    have he : g (m.estimate n ω) = u.estimate n ω := by
      change g (freeTruth e (u.estimate n ω)) = _
      obtain ⟨z,hz⟩ := hg.1.2
      rw [← hz]
      exact congrArg g (show freeTruth e (g z) = z by ext j; exact chart_free e p z j)
    apply hb
    refine ⟨show g (m.estimate n ω) ∈ D from he.symm ▸ hg.1.1, fun z hz ↦ ?_⟩
    change sampleLogLikelihood s (L f) n ω (g z) ≤
      sampleLogLikelihood s (L f) n ω (g (m.estimate n ω))
    rw [he]
    exact hg.2 (show g z ∈ D ∩ range g from ⟨hz,mem_range_self _⟩)
  let _ := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  exact ⟨m,hfit,coordinate_consistent h hl hp s e m hfit⟩

end Asymptotics.GQuantileWald
end
