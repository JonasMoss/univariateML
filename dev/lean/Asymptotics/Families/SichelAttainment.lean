module

public import Asymptotics.Families.Sichel
public import UnivariateML.Family.SichelIndex

set_option linter.style.header false

/-! # Sichel likelihood attainment at fixed truth

The five count masses used for global consistency confine all competitive
fits to a compact subset of the positive parameter space, on events
whose probability tends to one. A finite maximizer then exists.

## Deviations

This is a probability limit, not an assertion of attainment on every
sample. A closed constraint set can enforce any combination of holds.
-/

@[expose] public section

open Filter Topology Set MeasureTheory ProbabilityTheory
open UnivariateML.Sichel UnivariateML.MixedPoisson

namespace Asymptotics.Sichel

theorem continuous_logDensity (k : ℕ) :
    ContinuousOn (logDensity k) (param ⁻¹' domain) := by
  intro p hp
  exact ((continuousAt_mass hp k).log (UnivariateML.Sichel.mass_pos hp k).ne').continuousWithinAt

theorem attainment {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Coeff} {H : Set Coeff} (hH : IsClosed H) (hp : p ∈ H ∩ param ⁻¹' domain)
    (sample : IIDSample P (UnivariateML.Sichel.law (param p))) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ q ∈ H ∩ param ⁻¹' domain,
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (H ∩ param ⁻¹' domain) q})
      atTop (𝓝 0) := by
  let D := H ∩ param ⁻¹' domain
  obtain ⟨r,hr,hrsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (open_domain.mem_nhds hp.2)
  let K := H ∩ Metric.closedBall p r
  have hk : IsCompact K := (isCompact_closedBall _ _).inter_left hH
  have hsub : K ⊆ D := fun _ hx ↦ ⟨hx.1,hrsub hx.2⟩
  have hpK : p ∈ K := ⟨hp.1,Metric.mem_closedBall_self hr.le⟩
  obtain ⟨δ,hδ,G,hG,h⟩ := excludes_away inter_subset_right hp sample hr
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x := 0)) hG
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hbad
  by_contra hgood
  have hw : ω ∈ G n := not_not.mp hgood
  have hcont : ContinuousOn (sampleLogLikelihood sample logDensity n ω) K :=
    continuousOn_finsetSum _ fun i _ ↦ (continuous_logDensity (sample.obs i ω)).mono
      (fun _ hx ↦ (hsub hx).2)
  obtain ⟨q,hq,hmax⟩ := hk.exists_isMaxOn ⟨p,hpK⟩ hcont
  apply hbad
  refine ⟨q,hsub hq,?_⟩
  intro u hu
  rcases le_total (dist u p) r with hl|hl
  · exact hmax (show u ∈ K from ⟨hu.1, Metric.mem_closedBall.mpr hl⟩)
  · apply le_trans _ (hmax hpK)
    have hgap := hδ.trans (h n ω hw u ⟨hu,hl⟩)
    apply le_of_not_gt
    intro he
    have hle := mul_le_mul_of_nonneg_left he.le (show 0 ≤ (n:ℝ)⁻¹ by positivity)
    exact hgap.not_ge (sub_nonpos.mpr hle)

end Asymptotics.Sichel
end
