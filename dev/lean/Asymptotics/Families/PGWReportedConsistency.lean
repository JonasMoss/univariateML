module

public import Asymptotics.Families.PGWConsistency
public import Asymptotics.Families.WeibullClanLogTransfer

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.PGW

@[expose] noncomputable def logParam (p : Param) : Param := (p.1,log p.2.1,p.2.2)
@[expose] noncomputable def physicalParam (p : Param) : Param := (p.1,exp p.2.1,p.2.2)

theorem logParam_mem {p : Param} (hp : p∈domain) : logParam p∈WeibullClan.chartDomain :=
  ⟨hp.1,hp.2.2⟩

theorem physicalParam_log {p : Param} (hp : p∈domain) : physicalParam (logParam p)=p := by
  unfold physicalParam logParam
  rw [exp_log hp.2.1]

theorem physicalParam_continuous : Continuous physicalParam := by unfold physicalParam; fun_prop

theorem law_pos_ae (p : Param) : ∀ᵐ x ∂law p,0<x := by
  apply (withDensity_absolutelyContinuous (volume.restrict (Ioi (0:ℝ))) _).ae_le
  exact ae_restrict_mem measurableSet_Ioi

theorem logChartDensity_log {p : Param} (hp : p∈domain) {x : ℝ} (hx : 0<x) :
    logChartDensity (log x) (logParam p)=logDensity x p+log x := by
  have H := logChartDensity_physical hp (log x)
  rwa [exp_log hx] at H

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform exclusion in the entire physical (shape, scale, exponent)
domain, after transferring the log-scale chart's exclusion. -/
theorem physical_full_domain_excludes {p : Param} (hp : p∈domain)
    (s : IIDSample P (law p)) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logDensity p) (domain∩{q | ε≤dist q p}) δ := by
  let t := logParam p
  let s₀ := s.mapObservations measurable_log
  have hν : (law p).map log=logChartLaw t := log_law_map hp
  let s' : IIDSample P (logChartLaw t) :=
    ⟨s₀.obs,s₀.independent,fun i ↦ by rw [← hν]; exact s₀.law i⟩
  obtain ⟨r,hr,H⟩ := Metric.continuousAt_iff.mp physicalParam_continuous.continuousAt ε hε
  obtain ⟨δ,hδ,G,hG,hgap⟩ := full_domain_excludes (logParam_mem hp) s' hr
  let T : Set Ω := {w | ∀ i : ℕ,0<s.obs i w}
  have hT : P Tᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := law_pos_ae p
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  refine ⟨δ,hδ,fun n ↦ G n∩T,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; simpa [hT] using measure_union_le (μ:=P) (G n)ᶜ Tᶜ
  · intro n w hw q hq
    have hse : r≤dist (logParam q) t := by
      by_contra! h
      have he := H h
      rw [physicalParam_log hq.1,physicalParam_log hp] at he
      exact (not_lt_of_ge hq.2) he
    have he := hgap n w hw.1 (logParam q) ⟨logParam_mem hq.1,hse⟩
    have hobs (i : ℕ) : s'.obs i w=log (s.obs i w) := rfl
    unfold meanGap empiricalMean at he ⊢
    simp only [smul_eq_mul] at he ⊢
    simp_rw [hobs,logChartDensity_log hp (hw.2 _),
      logChartDensity_log hq.1 (hw.2 _),Finset.sum_add_distrib] at he
    linarith

theorem physical_consistent_near {p : Param} (hp : p∈domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (slack : ℕ → Ω → ℝ)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈domain ∧
      meanGap s logDensity p n w (m.estimate n w)≤slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=domain) (C:=meanGap s logDensity p)
    (domain:=domain) (slack:=slack) ?_ ?_ hs hm
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · exact fun ε hε ↦ physical_full_domain_excludes hp s hε

end Asymptotics.PGW
end
