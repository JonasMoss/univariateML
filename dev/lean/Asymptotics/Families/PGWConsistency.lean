module

public import Asymptotics.Families.PGWClosedChartLaw
public import Asymptotics.Families.WeibullClanCompactKL

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.PGW
open WeibullClan
local notation "D" => UnivariateML.PGWEnvelope.chartDomain

theorem closedLog_upper {p : Param} (hp : p∈D) (y : ℝ) :
    closedLog y p≤log p.1 := by
  by_cases h : p.2.2=0
  · rw [closedLog_zero h hp]
    have ht : 0<p.2.1*exp (p.1*y) := mul_pos hp.2.1 (exp_pos _)
    have H := log_le_sub_one_of_pos ht
    rw [log_mul hp.2.1.ne' (exp_pos _).ne',log_exp] at H
    unfold UnivariateML.PGWEnvelope.loss
    nlinarith [quadratic_le_exp_of_nonneg ht.le,sq_nonneg (p.2.1*exp (p.1*y)-1)]
  · have hh : 0<p.2.2 := lt_of_le_of_ne hp.2.2 (Ne.symm h)
    rw [closedLog_back hp hh]
    exact bounded_shape_log_upper (closedBack_mem hp hh) le_rfl y

theorem closedBack_continuousAt {p : Param} (hp : p∈D) (hh : 0<p.2.2) :
    ContinuousAt closedBack p := by
  unfold closedBack
  have hb := hp.1.ne'
  have hc := hh.ne'
  have hr := (mul_pos hh hp.2.1).ne'
  fun_prop (disch := assumption)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem closed_chart_compact_excludes {p : Param} (hp : p∈WeibullClan.chartDomain)
    (s : IIDSample P (logChartLaw p)) (K : Set Param) (hK : IsCompact K) (hD : K⊆D)
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logChartDensity p)
      (WeibullClan.chartDomain ∩ closedChart ⁻¹' (K∩{q | ε≤dist q (closedChart p)})) δ := by
  let t := closedChart p
  have ht := closedChart_mem hp
  have hν : logChartLaw p=volume.withDensity (fun x ↦ ENNReal.ofReal (exp (closedLog x t))) := by
    unfold logChartLaw
    apply congrArg volume.withDensity
    funext x
    rw [show closedLog x t=logChartDensity x p from closedLog_chart hp x]
  let s' : IIDSample P (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (closedLog x t)))) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [← hν]; exact s.law i⟩
  have hi : Integrable (fun x ↦ closedLog x t) (volume.withDensity
      (fun x ↦ ENNReal.ofReal (exp (closedLog x t)))) := by
    rw [← hν]
    simp_rw [show ∀ x,closedLog x t=logChartDensity x p from closedLog_chart hp]
    exact pgw_truth_log_integrable hp
  let A := K∩{q | ε≤dist q t}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hAt : t∉A := by simp [A,hε.not_ge]
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=Prod.fst) continuous_fst.continuousOn
  have hupper (y : ℝ) (q : Param) (hq : q∈K) : closedLog y q≤log (max 1 B) :=
    (closedLog_upper (hD hq) y).trans (log_le_log (hD hq).1 ((hB ⟨q,hq,rfl⟩).trans (le_max_right _ _)))
  letI : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (closedLog x t)))) :=
    (s'.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨δ,hδ,H⟩ := compact_log_excludes ht s' hD hA inter_subset_left hAt
    (fun q hq ↦ closedLog_continuous hq) closedLog_continuousOn
    (fun q hq ↦ closedLog_integrable hq) (fun q hq ↦ closedLog_integral hq)
    (fun q hq hn ↦ by by_contra! h; exact hn (closedLog_identifiable hq ht (fun x ↦ (h x).symm)))
    hi (integrable_const (log (max 1 B))) hupper
  obtain ⟨G,hG,hE⟩ := H
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  have H := hE n w hw (closedChart q) hq.2
  have hs (i : ℕ) (w : Ω) : s'.obs i w=s.obs i w := rfl
  unfold meanGap empiricalMean at H ⊢
  simp_rw [hs,closedLog_chart hp,closedLog_chart hq.1] at H
  exact H

/-- Full-domain, positive-margin separation at every interior PGW truth
in log-scale coordinates. This excludes all escapes and every compact
competitor, including the Gompertz boundary of the closed chart. -/
theorem full_domain_excludes {p : Param} (hp : p∈WeibullClan.chartDomain)
    (s : IIDSample P (logChartLaw p)) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0, Excludes P (meanGap s logChartDensity p)
      (WeibullClan.chartDomain∩{q | ε≤dist q p}) δ := by
  obtain ⟨K,hK,hD,δ₁,hδ₁,H₁⟩ := closed_chart_confines hp s
  have h : ContinuousAt closedBack (closedChart p) :=
    closedBack_continuousAt (closedChart_mem hp) (inv_pos.mpr hp.2)
  obtain ⟨r,hr,hr'⟩ := Metric.continuousAt_iff.mp h ε hε
  obtain ⟨δ₂,hδ₂,H₂⟩ := closed_chart_compact_excludes hp s K hK hD hr
  refine ⟨min δ₁ δ₂,lt_min hδ₁ hδ₂,(H₁.union H₂).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : closedChart q∈K
  · refine Or.inr ⟨hq.1,h,?_⟩
    by_contra! hdist
    have H := hr' (show dist (closedChart q) (closedChart p)<r from lt_of_not_ge hdist)
    rw [closedBack_chart hq.1,closedBack_chart hp] at H
    exact (not_lt_of_ge hq.2) H
  · exact Or.inl ⟨hq.1,h⟩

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

end Asymptotics.PGW
end
