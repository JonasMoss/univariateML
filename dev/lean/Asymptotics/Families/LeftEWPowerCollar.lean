module

public import Asymptotics.Families.LeftPowerCollar

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWPowerCollar
open LeftPowerCollar WeibullClan ExpWeibull
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def inverseScore (q : ℝ×ℝ) := 1+q.1+q.1⁻¹+|q.2|

theorem inverse_superlevel (d : Fin 2→ℝ) (hd : Function.Injective d) (M : ℝ) :
    ∃ R>0,∀ q∈inverseDomain,M≤∑ i,inverseLog (-d i) q→inverseScore q≤R := by
  let c := |d 1-d 0|/8
  have hc : 0<c := div_pos (abs_pos.mpr (sub_ne_zero.mpr (fun h ↦ (by decide : (1:Fin 2)≠0) (hd h)))) (by norm_num)
  let l := exp (M/2)
  let K := (|M|+2*|log c|+2)/(2*c)
  let B := |d 0|+(2*(2*|log K|+|M|))/l
  have hl : 0<l := exp_pos _
  have hK : 0<K := by unfold K; positivity
  have hB : 0≤B := by unfold B; positivity
  refine ⟨1+K+l⁻¹+B,by positivity,?_⟩
  intro q hq hv
  have hk : 0<q.1 := hq
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i (_ : i∈(Finset.univ : Finset (Fin 2))) ↦ inverseLog_upper hq (-d i))
  simp only [Fin.sum_univ_two] at H hv
  have hS : |d 1-d 0|≤|-d 0-q.2|+|-d 1-q.2| := by
    have h := abs_sub (-d 0-q.2) (-d 1-q.2)
    rwa [show -d 0-q.2-(-d 1-q.2)=d 1-d 0 by ring] at h
  have hk1 : l≤q.1 := by
    have h : M≤2*log q.1 := by
      nlinarith only [H,hv,mul_nonneg hk.le (abs_nonneg (-d 0-q.2)),mul_nonneg hk.le (abs_nonneg (-d 1-q.2))]
    unfold l
    rw [← exp_log hk]
    exact exp_le_exp.mpr (by linarith)
  have hk2 : q.1≤K := by
    have h := log_le_sub_one_of_pos (mul_pos hk hc)
    rw [log_mul hk.ne' hc.ne'] at h
    have hS' := mul_le_mul_of_nonneg_left hS hk.le
    have hC : 2*c*q.1≤|M|+2*|log c|+2 := by
      unfold c
      unfold c at h
      nlinarith only [H,hv,h,hS',neg_abs_le M,neg_abs_le (log (|d 1-d 0|/8))]
    unfold K
    exact (le_div_iff₀ (by positivity : 0<2*c)).mpr (by linarith)
  have hi : q.1⁻¹≤l⁻¹ := (inv_le_inv₀ hk hl).mpr hk1
  have hm : |q.2|≤B := by
    have hlK := log_le_log hk hk2
    have hY : |q.2|≤|d 0|+|-d 0-q.2| := by
      have h := abs_sub (-d 0) (-d 0-q.2)
      rw [show -d 0-(-d 0-q.2)=q.2 by ring,abs_neg] at h
      exact h
    have hA := mul_le_mul_of_nonneg_right hk1 (abs_nonneg (-d 0-q.2))
    have hC : l*|-d 0-q.2|≤2*(2*|log K|+|M|) := by
      nlinarith only [H,hv,hlK,hA,le_abs_self (log K),neg_abs_le M,mul_nonneg hk.le (abs_nonneg (-d 1-q.2))]
    unfold B
    have hD := (le_div_iff₀ hl).mpr (by nlinarith only [hC] : |-d 0-q.2| * l≤2*(2*|log K|+|M|))
    linarith
  unfold inverseScore
  linarith

theorem inverse_excludes {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ δ>0,Excludes P (meanGap s (logComparison a inverseLog (0,0)) (0,0)) inverseDomain δ := by
  obtain ⟨R,hR,δ,hδ,hE⟩ := block_escape ha s
    (D:=inverseDomain) (p₀:=(0,0)) (by intro h; exact (lt_irrefl (0:ℝ)) h)
    inverseLog inverseScore (fun q hq ↦ by unfold inverseScore; have h : 0<q.1 := hq; positivity)
    (fun q _ ↦ inverseLog_continuous q) (fun q hq ↦ inverseLog_integrable hq)
    (fun q hq ↦ inverseLog_integral hq) (fun q _ ↦ inverseLog_concave q)
    inverseLog_continuousOn inverse_superlevel
  let K := Icc R⁻¹ R ×ˢ Icc (-R) R
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hKD : K⊆inverseDomain := fun q hq ↦ (inv_pos.mpr hR).trans_le hq.1.1
  obtain ⟨e,he,hF⟩ := compact_margin ha s hK (p₀:=(0,0))
    (by intro h; exact (lt_irrefl (0:ℝ)) (hKD h)) inverseLog
    (fun q _ ↦ inverseLog_continuous q) (fun q hq ↦ inverseLog_integrable (hKD hq))
    (fun q hq ↦ inverseLog_integral (hKD hq)) (fun y ↦ (inverseLog_continuousOn y).mono hKD)
    (log R) (fun y q hq ↦ (inverseLog_upper (hKD hq) y).trans (by
      have h : 0<q.1 := hKD hq
      linarith [log_le_log h hq.1.2,mul_nonneg h.le (abs_nonneg (y-q.2))]))
  refine ⟨min δ e,lt_min hδ he,(hE.union hF).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : R < inverseScore q
  · exact Or.inl ⟨hq,h⟩
  · apply Or.inr
    have hk : 0<q.1 := hq
    have H : inverseScore q≤R := le_of_not_gt h
    unfold inverseScore at H
    have hi : q.1⁻¹≤R := by linarith [abs_nonneg q.2]
    have hlo := (inv_le_inv₀ hR (inv_pos.mpr hk)).mpr hi
    rw [inv_inv] at hlo
    exact ⟨⟨hlo,by linarith [inv_pos.mpr hk,abs_nonneg q.2]⟩,abs_le.mp (by linarith [inv_pos.mpr hk])⟩

noncomputable def stripScore (q : ExpWeibull.Param) := 1+|q.2.1|+q.2.2+q.2.2⁻¹

theorem strip_excludes {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {l B : ℝ} (hl : 0<l) :
    ∃ δ>0,Excludes P (meanGap s (logComparison a logChartDensity (0,0,0)) (0,0,0))
      {q∈chartDomain | l≤q.1 ∧ q.1≤B} δ := by
  let D := {q∈chartDomain | l≤q.1 ∧ q.1≤B}
  obtain ⟨R,hR,δ,hδ,hE⟩ := block_escape ha s (D:=D) (p₀:=(0,0,0))
    (by intro h; have H := h.1.1; norm_num at H)
    logChartDensity stripScore (fun q hq ↦ by unfold stripScore; have h := hq.1.2; positivity)
    (fun q _ ↦ logChartDensity_continuous q) (fun q hq ↦ logChartDensity_integrable hq.1.1 hq.1.2)
    (fun q hq ↦ logChartDensity_integral hq.1.1 hq.1.2)
    (fun q hq ↦ logChartDensity_concave hq.1.2.le)
    (fun y ↦ (expweibull_chart_continuousOn y).mono fun _ h ↦ h.1) (by
      intro d hd M
      obtain ⟨R,hR,H⟩ := strip_superlevel_bounded (by decide : 2≤2) (fun i ↦ -d i)
        (fun i j h ↦ hd (neg_injective h)) hl M (B:=B)
      exact ⟨R,hR,fun p hp h ↦ H p hp.1 hp.2.1 hp.2.2 h⟩)
  · let K := Icc l B ×ˢ (Icc (-R) R ×ˢ Icc R⁻¹ R)
    have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
    have hKD : K⊆chartDomain := fun q hq ↦ ⟨hl.trans_le hq.1.1,(inv_pos.mpr hR).trans_le hq.2.2.1⟩
    obtain ⟨e,he,hF⟩ := compact_margin ha s hK (p₀:=(0,0,0))
      (by intro h; have H := (hKD h).1; norm_num at H) logChartDensity
      (fun q _ ↦ logChartDensity_continuous q) (fun q hq ↦ logChartDensity_integrable (hKD hq).1 (hKD hq).2)
      (fun q hq ↦ logChartDensity_integral (hKD hq).1 (hKD hq).2)
      (fun y ↦ (expweibull_chart_continuousOn y).mono hKD)
      (log (max 1 B)+log R) (fun y q hq ↦ (logChartDensity_upper (hKD hq).2 y).trans (by
        linarith [log_le_log (hKD hq).1 (hq.1.2.trans (le_max_right (1:ℝ) B)),
          log_le_log (hKD hq).2 hq.2.2.2]))
    refine ⟨min δ e,lt_min hδ he,(hE.union hF).mono ?_ le_rfl⟩
    intro q hq
    by_cases h : R<stripScore q
    · exact Or.inl ⟨hq,h⟩
    · apply Or.inr
      have hc := hq.1.2
      have H := le_of_not_gt h
      unfold stripScore at H
      have hi : q.2.2⁻¹≤R := by linarith [abs_nonneg q.2.1]
      have hlo := (inv_le_inv₀ hR (inv_pos.mpr hc)).mpr hi
      rw [inv_inv] at hlo
      exact ⟨hq.2,abs_le.mp (by linarith [inv_pos.mpr hc]),⟨hlo,by linarith [inv_pos.mpr hc,abs_nonneg q.2.1]⟩⟩


theorem inverse_trace_margin {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m>0,Tendsto (fun n ↦ (Measure.pi fun _ : Fin n ↦ expMeasure a).real
      {d | log a-1-m < inverseTrace n (fun i ↦ -d i)}) atTop (𝓝 0) := by
  obtain ⟨δ,hδ,G,hG,hgap⟩ := inverse_excludes ha s
  let T := log a-1
  let H (n : ℕ) : Set Ω := {ω | empiricalMean s (fun d ↦ log a-a*d) n ω<T+δ/2}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have M : AEMeasurable (empiricalMean s (fun d ↦ log a-a*d) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (show Measurable (fun d : ℝ ↦ log a-a*d) by fun_prop).comp_aemeasurable
            (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
      exact nullMeasurableSet_lt M aemeasurable_const
    · filter_upwards [s.empiricalMean_tendsto_ae (show Measurable (fun d : ℝ ↦ log a-a*d) by fun_prop)
        (truth_integrable ha)] with w hw
      rw [truth_mean ha] at hw
      exact hw.eventually (Iio_mem_nhds (show T<T+δ/2 by linarith))
  refine ⟨δ/2,half_pos hδ,?_⟩
  have hbound (n : ℕ) : (Measure.pi fun _ : Fin n ↦ expMeasure a)
      {d | T-δ/2 < inverseTrace n (fun i ↦ -d i)}≤P (G n)ᶜ+P (H n)ᶜ := by
    have h := s.tupleLaw (index:=fun i : Fin n ↦ (i:ℕ)) Fin.val_injective
    have hm : Measurable (fun d : Fin n→ℝ ↦ inverseTrace n (fun i ↦ -d i)) :=
      (inverseTrace_measurable n).comp (by fun_prop)
    rw [← h.map_eq,Measure.map_apply_of_aemeasurable h.aemeasurable (measurableSet_lt measurable_const hm)]
    apply le_trans (measure_mono (t:=(G n)ᶜ∪(H n)ᶜ) ?_) (measure_union_le _ _)
    intro w hw
    by_contra! hn
    have hg : w∈G n := by by_contra h; exact hn (Or.inl h)
    have hh : w∈H n := by by_contra h; exact hn (Or.inr h)
    have hb : inverseTraceE n (fun i ↦ -s.obs i w)≤((T-δ/2 : ℝ) : EReal) := by
      apply iSup_le
      intro q
      apply EReal.coe_le_coe_iff.mpr
      have hq := hgap n w hg q.val q.prop
      have hne : q.val≠(0,0) := by intro h; have hk : 0<q.val.1 := q.prop; rw [h] at hk; norm_num at hk
      unfold meanGap empiricalMean at hq
      simp only [logComparison,if_neg hne,if_pos rfl,smul_eq_mul] at hq
      have he : (fun d : ℝ ↦ logComparison a inverseLog (0,0) d (0,0))=fun d ↦ log a-a*d := by
        funext d; simp [logComparison]
      have he' : empiricalMean s (fun d ↦ inverseLog (-d) q.val) n w=
          (∑ i : Fin n,inverseLog (-s.obs i w) q.val)/n := by
        unfold empiricalMean
        rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul]
        ring
      have hq' := hgap n w hg q.val q.prop
      unfold meanGap at hq'
      rw [he,show (fun d ↦ logComparison a inverseLog (0,0) d q.val)=fun d ↦ inverseLog (-d) q.val from
        funext fun d ↦ by simp [logComparison,hne],he'] at hq'
      change empiricalMean s (fun d ↦ log a-a*d) n w<T+δ/2 at hh
      linarith
    have hb' := EReal.toReal_le_toReal hb (inverseTraceE_ne_bot _ _) (EReal.coe_ne_top _)
    change T-δ/2 < inverseTrace n (fun i ↦ -s.obs i w) at hw
    exact (not_lt_of_ge hb') hw
  letI := isProbabilityMeasure_expMeasure ha
  apply (ENNReal.tendsto_toReal_zero_iff (fun n ↦ measure_ne_top _ _)).mpr
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using hG.add hH)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall hbound)

theorem small_shape_excludes {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ B>0,∃ δ>0,Excludes P (meanGap s (logComparison a logChartDensity (0,0,0)) (0,0,0))
      {q∈chartDomain | q.1<B} δ := by
  letI := isProbabilityMeasure_expMeasure ha
  obtain ⟨m,hm,hbad⟩ := inverse_trace_margin ha s
  let L (d : ℝ) (q : ExpWeibull.Param) := logChartDensity (-d) q
  have hI (q : ExpWeibull.Param) (hq : q∈chartDomain) : Integrable (fun d ↦ exp (L d q)) := by
    simpa [L] using (integrable_comp_mul_left_iff (fun y ↦ exp (logChartDensity y q))
      (show (-1:ℝ)≠0 by norm_num)).mpr (logChartDensity_integrable hq.1 hq.2)
  have hN (q : ExpWeibull.Param) (hq : q∈chartDomain) : (∫ d,exp (L d q))=1 := by
    simpa [L,logChartDensity_integral hq.1 hq.2] using Measure.integral_comp_mul_left
      (fun y ↦ exp (logChartDensity y q)) (-1)
  have hC (q : ExpWeibull.Param) (hq : q∈chartDomain) : ConcaveOn ℝ univ (fun d ↦ L d q) := by
    refine ⟨convex_univ,?_⟩
    intro x _ y _ a b ha hb hab
    have H := (logChartDensity_concave hq.2.le).2 (mem_univ (-x)) (mem_univ (-y)) ha hb hab
    simp only [smul_eq_mul] at H ⊢
    unfold L
    convert H using 1 <;> ring_nf
  obtain ⟨n,hn,B,hB,g,hg,hgi,hbound,hgap⟩ :=
    expected_small_shape_envelope (ν:=expMeasure a) (domain:=chartDomain) (b:=fun q ↦ q.1) (L:=L)
      (fun q hq ↦ hq.1) hC (fun q _ ↦ (logChartDensity_continuous q).comp continuous_neg)
      hI hN (fun d ↦ expweibull_chart_continuousOn (-d))
      (fun d ↦ atomless (a:=a) d) (pair_spike ha)
      (fun n d ↦ inverseTrace n (fun i ↦ -d i)) (fun n ↦ (inverseTrace_measurable n).comp (by fun_prop))
      (log a-1) m hm hbad (by
        intro n hn d hd ε hε
        exact expweibull_small_shape_trace n hn (fun i ↦ -d i) (fun i j h ↦ hd (neg_injective h)) ε hε)
  have hnR : 0<(n:ℝ) := by exact_mod_cast (show 0<n by omega)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope s (show 0<n by omega)
    (show Measurable (fun d ↦ logComparison a logChartDensity (0,0,0) d (0,0,0)) by simp [logComparison]; fun_prop)
    (show Integrable (fun d ↦ logComparison a logChartDensity (0,0,0) d (0,0,0)) (expMeasure a) by simpa [logComparison] using truth_integrable ha)
    (hg.const_mul (n:ℝ)) (hgi.const_mul (n:ℝ)) ?_ ?_
  · filter_upwards [hbound] with d hd q hq
    have hne : q≠(0,0,0) := by intro h; have H := hq.1.1; rw [h] at H; norm_num at H
    unfold finLogLikelihood
    simp only [logComparison,if_neg hne]
    have H := (div_le_iff₀ hnR).mp (hd q hq.1 hq.2)
    unfold L at H
    linarith
  · rw [integral_const_mul]
    simp [logComparison]
    rw [truth_mean ha]
    exact mul_lt_mul_of_pos_left hgap hnR

theorem bounded_shape_excludes {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) (B : ℝ) :
    ∃ δ>0,Excludes P (meanGap s (logComparison a logChartDensity (0,0,0)) (0,0,0))
      {q∈chartDomain | q.1≤B} δ := by
  obtain ⟨l,hl,d,hd,hE⟩ := small_shape_excludes ha s
  obtain ⟨e,he,hF⟩ := strip_excludes ha s (B:=B) hl
  refine ⟨min d e,lt_min hd he,(hE.union hF).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q.1<l
  · exact Or.inl ⟨hq.1,h⟩
  · exact Or.inr ⟨hq.1,le_of_not_gt h,hq.2⟩

#print axioms bounded_shape_excludes
#print axioms inverse_excludes
#print axioms strip_excludes
end Asymptotics.LeftEWPowerCollar
