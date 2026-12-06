module
public import Asymptotics.Families.ExpWeibullSmallShape
public import Asymptotics.Families.ExpWeibullStripConfine
public import Asymptotics.Families.ExpWeibullCompact
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.ExpWeibull
open WeibullClan
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem full_domain_excludes {p : Param} (hp : p∈chartDomain)
    (s : IIDSample P (logChartLaw p)) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logChartDensity p)
      (chartDomain∩{q | ε≤dist q p}) δ := by
  obtain ⟨a,ha,δa,hδa,haE⟩ := expweibull_small_shape_excludes hp s
  obtain ⟨B,hB,δB,hδB,hBE⟩ := expweibull_large_shape_excludes hp s
  obtain ⟨K,hK,hKD,δK,hδK,hKE⟩ := bounded_shape_confines hp s (B:=B) ha
  obtain ⟨δc,hδc,hcE⟩ := compact_separation hp s K hK hKD hε
  refine ⟨min (min (min δa δB) δK) δc,lt_min (lt_min (lt_min hδa hδB) hδK) hδc,
    (((haE.union hBE).union hKE).union hcE).mono ?_ le_rfl⟩
  intro q hq
  by_cases hk : q∈K
  · exact Or.inr ⟨hk,hq.2⟩
  · apply Or.inl
    by_cases hsmall : q.1<a
    · exact Or.inl (Or.inl ⟨hq.1,hsmall⟩)
    · by_cases hlarge : B<q.1
      · exact Or.inl (Or.inr ⟨hq.1,hlarge⟩)
      · exact Or.inr ⟨⟨hq.1,le_of_not_gt hsmall,le_of_not_gt hlarge⟩,hk⟩

/-- Consistency of every sequence competitive against the truth, including
near-maximizers on every slice containing the truth. -/
theorem consistent_near {p : Param} (hp : p∈WeibullClan.chartDomain)
    (s : IIDSample P (logChartLaw p)) (m : EstimatorSequence Ω Param)
    (slack : ℕ → Ω → ℝ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈WeibullClan.chartDomain ∧
      meanGap s logChartDensity p n w (m.estimate n w)≤slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=WeibullClan.chartDomain)
    (C:=meanGap s logChartDensity p) (domain:=WeibullClan.chartDomain) (slack:=slack)
    ?_ ?_ hs hm
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · exact fun ε hε ↦ full_domain_excludes hp s hε

theorem mle_consistent {p : Param} (hp : p∈WeibullClan.chartDomain)
    (s : IIDSample P (logChartLaw p)) (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability s logChartDensity WeibullClan.chartDomain m) :
    Consistent P m.estimate p := by
  apply consistent_near hp s m (fun _ _ ↦ 0) ?_ ?_
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [hε.not_ge]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      refine ⟨hgood.1,?_⟩
      apply sub_nonpos.mpr
      exact mul_le_mul_of_nonneg_left (hgood.2 hp) (by positivity))

end Asymptotics.ExpWeibull
end
