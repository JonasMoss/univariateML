module

public import Asymptotics.Endpoint.GEVCritical
public import Asymptotics.Families.GEVRegular

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Full-domain exclusion in the reflected, translated data coordinates.
The truth has negative shape, but competitors range over the entire
library domain (including nonnegative shapes and the Gumbel seam). -/
theorem negative_full_domain_excludes {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, Excludes P (gap s)
      (fitDomain ∩ {p | ε≤dist p (unchart (0,a,α))}) δ := by
  obtain ⟨K,hK,hdom,δ,hδ,hE⟩ := confinement_above_one ha hα s
  obtain ⟨η,hη,hS⟩ := compact_separation_above_one ha hα s K hK hdom ε hε
  refine ⟨min δ η,lt_min hδ hη, (hE.union hS).mono ?_ le_rfl⟩
  intro p hp
  by_cases hk : p∈K
  · exact Or.inr ⟨hk,hp.2⟩
  · exact Or.inl ⟨hp.1,hk⟩

/-- Consistency of every competitive sequence with vanishing mean gap
at negative-shape truths, including the regular subrange α>2.
This is independent of the existence of an exact maximizer. -/
theorem negative_consistent_of_competitive {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (slack : ℕ → Ω → ℝ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈fitDomain ∧
      gap s n w (m.estimate n w)≤slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (unchart (0,a,α)) := by
  obtain ⟨K,hK,hdom,hE⟩ := confinement_above_one ha hα s
  exact consistent_of_positive_excludes m hE
    (compact_separation_above_one ha hα s K hK hdom) hs hm

/-- In particular the regular negative-shape truth admits full-domain
global-fit consistency, with no restrictions on competing shapes. -/
theorem negative_consistency {a α : ℝ} (ha : 0<a) (hα : 2<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart (0,a,α)) :=
  negative_consistent_of_competitive ha (by linarith) s m (fun _ _ ↦ 0)
    (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds))
    (competitive ha (by linarith) s m hm)

end Asymptotics.Endpoint.GEV

end
