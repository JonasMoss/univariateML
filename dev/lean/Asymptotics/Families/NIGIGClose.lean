module

public import Asymptotics.Families.NIGIGFit
public import Asymptotics.Families.NIGIGSup

set_option linter.style.header false

/-! # The set of near-maximizers at positive-rate IG truth

The tolerance leaves room for an approximation from a dense set
within the larger 1/n likelihood tolerance.

## Deviations

This set is confined to ordinary finite parameters.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGApprox
open NIGDistinctEscape NIGContinuationIGLaw Face

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def Close (s : IIDSample P (law h t)) (n : ℕ) (ω : Ω) (p : Param) : Prop :=
  p ∈ feasible ∧ ∀ q ∈ feasible, sampleLogLikelihood s nigLog n ω q ≤
    sampleLogLikelihood s nigLog n ω p + (n : ℝ)⁻¹ / 2

theorem exists_close [IsProbabilityMeasure P] (s : IIDSample P (law h t)) :
    ∀ᶠ i in highProbability P, ∃ p, Close s i.1 i.2 p := by
  obtain ⟨m, hm⟩ := exists_near s
  have hu : ∀ᶠ z in highProbability P, m.estimate z.1 z.2 ∈ feasible ∧ ∀ p ∈ feasible,
      sampleLogLikelihood s nigLog z.1 z.2 p ≤
      sampleLogLikelihood s nigLog z.1 z.2 (m.estimate z.1 z.2) + (z.1:ℝ)⁻¹ := hm
  filter_upwards [hu, highProbability_atTop P (eventually_gt_atTop 0)] with i h hn
  let F := sampleLogLikelihood s nigLog i.1 i.2
  have hb : BddAbove (F '' feasible) := by
    refine ⟨F (m.estimate i.1 i.2) + (i.1 : ℝ)⁻¹, ?_⟩
    rintro _ ⟨p, hp, rfl⟩
    exact h.2 p hp
  have hd : feasible.Nonempty := ⟨_, h.1⟩
  obtain ⟨_, ⟨p, hp, rfl⟩, hg⟩ := exists_lt_of_lt_csSup (hd.image F)
    (sub_lt_self _ (show 0 < (i.1 : ℝ)⁻¹ / 2 by positivity))
  exact ⟨p, hp, fun q hq ↦ (le_csSup hb (mem_image_of_mem F hq)).trans
    (sub_lt_iff_lt_add.mp hg).le⟩

end Asymptotics.NIGIGApprox
