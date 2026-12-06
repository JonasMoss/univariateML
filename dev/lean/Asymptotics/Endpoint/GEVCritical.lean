module

public import Asymptotics.Endpoint.GEVReported
import all Asymptotics.Endpoint.GEVConfine
import Asymptotics.Endpoint.TriangFit

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal Matrix
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem confinement_above_one {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ fitDomain ∧
      ∃ δ > 0, Excludes P (gap s) (fitDomain \ K) δ := by
  obtain ⟨L,hL,δl,hδl,hl⟩ := small_scale_excludes ha h1 s
  obtain ⟨U,hU,δu,hδu,hu⟩ := large_scale_excludes ha h1 s
  obtain ⟨B,hB,δb,hδb,hb⟩ := location_excludes ha h1 hL hU s
  let K : Set Param := Icc (-B) B ×ˢ (Icc L U ×ˢ Icc (-1) 1)
  refine ⟨K,isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc),?_,
    min (min δl δu) δb,lt_min (lt_min hδl hδu) hδb,?_⟩
  · intro p hp
    exact ⟨hL.trans_le hp.2.1.1,hp.2.2.1,hp.2.2.2⟩
  · apply ((hl.union hu).union hb).mono _ le_rfl
    intro p hp
    by_cases hn : p.2.1 ≤ L
    · exact Or.inl (Or.inl ⟨hp.1,hn⟩)
    · by_cases hx : U ≤ p.2.1
      · exact Or.inl (Or.inr ⟨hp.1,hx⟩)
      · right
        refine ⟨hp.1,(le_of_not_ge hn),(le_of_not_ge hx),?_⟩
        by_contra! h
        exact hp.2 ⟨⟨(abs_lt.mp h).1.le,(abs_lt.mp h).2.le⟩,
          ⟨(le_of_not_ge hn),(le_of_not_ge hx)⟩,hp.1.2⟩

theorem compact_separation_above_one {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (K : Set Param)
    (hK : IsCompact K) (hdom : K ⊆ fitDomain) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (gap s)
      (K ∩ {p | ε ≤ dist p (unchart (0,a,α))}) δ := by
  classical
  let A := K ∩ {p | ε ≤ dist p (unchart (0,a,α))}
  have hc : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have h (p : A) := compact_sqrt_envelope ha h1 K hK hdom p.prop.1 (by
    intro he
    have hh := p.prop.2
    change ε ≤ dist (p:Param) (unchart (0,a,α)) at hh
    rw [he,dist_self] at hh
    linarith)
  choose U g ho hz hm hi hbound hgap using h
  obtain ⟨F,hF⟩ := hc.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P := P) F (fun i ↦ K ∩ U i)
    (fun i _ ↦ excludes_of_extended_envelope s ((density_measurable a α).log)
      (truth_log_integrable ha h1) (hm i) (hi i) (by
        filter_upwards [hbound i,(edgeLaw ha (show 0 < α by linarith)).distance_pos] with d hd hpos q hq
        exact (logDensity_le_sqrtContrast ha h1 hpos (hdom hq.1)).trans
          (EReal.coe_le_coe_iff.mpr (hd q hq))) (hgap i))
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro z hz'
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hz')
  obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hit,hz'.1,hiU⟩⟩

theorem consistency_above_one {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    Consistent P m.estimate (unchart (0,a,α)) := by
  obtain ⟨K,hK,hdom,hconf⟩ := confinement_above_one ha h1 s
  exact consistent_of_positive_excludes m hconf
    (compact_separation_above_one ha h1 s K hK hdom)
    (tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds)) (competitive ha h1 s m hm)



theorem critical_edge_score {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : ℝ) :
    TendstoInDistribution (fun n ω ↦ Edge.score (distanceLaw a 2) 2 (criticalRate n)
      n (fun i ↦ s.obs i ω) v) atTop id (fun _ ↦ P)
      (gaussianReal (-(a⁻¹)^2*v) ((a⁻¹)^2).toNNReal) := by
  let := distanceLaw_probability (α := 2) ha
  simpa [coefficient, Real.rpow_natCast, criticalRate] using
    Edge.critical_score (edgeLaw ha (by norm_num : (0:ℝ)<2))
      (edgeDensity ha (by norm_num : (1:ℝ)<2)) s v


/-- At the critical shape the smooth part of the endpoint score is linear
in the distance; its centered sum vanishes at the critical scale. -/
theorem critical_powerScore (a d : ℝ) : powerScore a 2 d = 2*(a⁻¹)^2*d := by
  unfold powerScore
  rw [show (2:ℝ)-1=1 by norm_num,Real.rpow_one,Real.rpow_two]

theorem critical_remainder {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,powerScore a 2 (s.obs i ω))-
        (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n)
      atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α := 2) ha
  have hm : Measurable (powerScore a 2) := by
    change Measurable (fun d ↦ powerScore a 2 d)
    simp_rw [critical_powerScore]
    fun_prop
  have hl : MemLp (powerScore a 2) 2 (distanceLaw a 2) :=
    (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr
      (powerScore_square_integrable ha (by norm_num : (1:ℝ)<2))
  exact Triang.remainder_sum_negligible s hm hl

/-- The full known-nuisance endpoint score at the truth has the same
Gaussian limit as its singular inverse-distance component. -/
theorem critical_truth_endpoint_score {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) :
    TendstoInDistribution (fun n ω ↦
      (∑ i ∈ Finset.range n,((s.obs i ω)⁻¹-powerScore a 2 (s.obs i ω)))/criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((a⁻¹)^2).toNNReal) := by
  have h := critical_edge_score ha s 0
  simp only [mul_zero, neg_zero] at h
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    have hm i := (s.law i).aemeasurable
    unfold powerScore
    fun_prop
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have hrem := tendstoInMeasure_iff_norm.mp (critical_remainder ha s) ε hε
    refine hrem.congr' ?_
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
    congr 1
    ext ω
    simp only [mem_setOf_eq,sub_zero,Real.norm_eq_abs]
    have hh := endpointScore_decomposition s n ω 0 hr (endpoint_mean ha (by norm_num : (1:ℝ)<2))
    simp only [show (2:ℝ)-1=1 by norm_num,one_div,zero_div,add_zero] at hh
    rw [hh,show Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0 -
      ((∑ i ∈ Finset.range n,powerScore a 2 (s.obs i ω))-
        (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n -
        Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0 =
      -(((∑ i ∈ Finset.range n,powerScore a 2 (s.obs i ω))-
        (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n) by ring,abs_neg]

/-- Information coefficient and the endpoint variance in physical units. -/
theorem critical_endpoint_variance {a : ℝ} (ha : 0<a) :
    2/(2*(a⁻¹)^2) = a^2 := by
  field_simp [ha.ne']


/-- Fixed critical shift of the smooth term is negligible, since
n/(n log n) goes to zero. -/
theorem critical_shift_remainder {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,powerScore a 2 (s.obs i ω+v/criticalRate n))-
        (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n)
      atTop (fun _ ↦ 0) := by
  let R n ω := ((∑ i ∈ Finset.range n,powerScore a 2 (s.obs i ω))-
    (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n
  let C (n : ℕ) := 2*(a⁻¹)^2*v*((n:ℝ)/(criticalRate n)^2)
  have hC : Tendsto C atTop (𝓝 0) := by
    have hh := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
    apply (show Tendsto (fun n : ℕ ↦ 2*(a⁻¹)^2*v*(Real.log n)⁻¹) atTop (𝓝 0) from
      by simpa only [mul_zero,Pi.inv_apply,Function.comp_apply] using hh.const_mul (2*(a⁻¹)^2*v)).congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    unfold C criticalRate
    rw [Real.sq_sqrt (mul_nonneg (Nat.cast_nonneg _) (Real.log_pos hn').le)]
    field_simp [show (n:ℝ)≠0 by positivity,(Real.log_pos hn').ne']
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hR := tendstoInMeasure_iff_norm.mp (critical_remainder ha s) (ε/2) (by linarith)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hR
    (Eventually.of_forall fun _ ↦ bot_le)
  have hCt : ∀ᶠ n in atTop, |C n|<ε/2 := hC.abs.eventually (Iio_mem_nhds (by simp; linarith))
  filter_upwards [hCt,
    eventually_gt_atTop (1:ℕ)] with n hn hn1
  have hn' : (1:ℝ)<n := by exact_mod_cast hn1
  have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
  apply measure_mono
  intro ω hw
  simp only [sub_zero,Real.norm_eq_abs,mem_ofPred_eq] at hw ⊢
  have he : ((∑ i∈Finset.range n,powerScore a 2 (s.obs i ω+v/criticalRate n))-
      (n:ℝ)*(∫ d,powerScore a 2 d ∂distanceLaw a 2))/criticalRate n = R n ω+C n := by
    simp_rw [critical_powerScore a, mul_add,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    unfold R C
    simp_rw [critical_powerScore a]
    ring
  rw [he] at hw
  have hab := abs_add_le (R n ω) (C n)
  have hn'' : |C n|<ε/2 := hn
  change ε/2≤|R n ω|
  linarith only [hab,hn'',hw]

theorem critical_shifted_endpoint_score {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (v : ℝ) :
    TendstoInDistribution (fun n ω ↦
      (∑ i ∈ Finset.range n,((s.obs i ω+v/criticalRate n)⁻¹-
        powerScore a 2 (s.obs i ω+v/criticalRate n)))/criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal (-(a⁻¹)^2*v) ((a⁻¹)^2).toNNReal) := by
  have h := critical_edge_score ha s v
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    have hm i := (s.law i).aemeasurable
    unfold powerScore
    fun_prop
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    have hrem := tendstoInMeasure_iff_norm.mp (critical_shift_remainder ha s v) ε hε
    refine hrem.congr' ?_
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
    congr 1
    ext ω
    simp only [mem_ofPred_eq,sub_zero,Real.norm_eq_abs]
    have hh := endpointScore_decomposition s n ω v hr (endpoint_mean ha (by norm_num : (1:ℝ)<2))
    simp only [show (2:ℝ)-1=1 by norm_num,one_div] at hh
    rw [hh,sub_sub_cancel_left,abs_neg]

/-- Known-nuisance endpoint oracle, using actual GEV likelihood crossings
and critical clearance. -/
theorem critical_endpoint_oracle_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*b.estimate n ω)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  let c := (a⁻¹)^2
  have hc : 0<c := by dsimp [c]; positivity
  have ha2 : 0<a^2 := sq_pos_of_pos ha
  let := distanceLaw_probability (α:=2) ha
  apply Threshold.distribution_of_tails (fun n ↦ (b.measurable_estimate n).aemeasurable.const_mul _)
  intro v
  let L n ω := (∑ i∈Finset.range n,((s.obs i ω+v/criticalRate n)⁻¹-
        powerScore a 2 (s.obs i ω+v/criticalRate n)))/criticalRate n
  have hL := critical_shifted_endpoint_score ha s v
  let g : ℝ → ℝ := fun x ↦ v+(a^2)*x
  have hg : Continuous g := by unfold g; fun_prop
  have hmap : (gaussianReal (-c*v) c.toNNReal).map g = gaussianReal 0 (a^2).toNNReal := by
    have he : g = (fun x : ℝ ↦ x+v) ∘ (fun x : ℝ ↦ a^2*x) := by funext x; unfold g; simp only [Function.comp_apply]; ring
    rw [he,← Measure.map_map (by fun_prop) (by fun_prop),
      gaussianReal_map_const_mul,gaussianReal_map_add_const]
    have hca : a^2*c=1 := by dsimp [c]; field_simp [ha.ne']
    congr 1
    · nlinarith only [congrArg (fun x : ℝ ↦ x*v) hca]
    · apply NNReal.eq
      simp [Real.coe_toNNReal _ hc.le,Real.coe_toNNReal _ ha2.le]
      nlinarith only [congrArg (fun x : ℝ ↦ a^2*x) hca]
  have hl := hL.continuous_comp hg
  have hl' : TendstoInDistribution (fun n ω ↦ g (L n ω)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (a^2).toNNReal) := by
    refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(gaussianReal (-c*v) c.toNNReal).map (g ∘ id),inferInstance⟩ : ProbabilityMeasure ℝ) =
        ⟨(gaussianReal 0 (a^2).toNNReal).map id,inferInstance⟩ := Subtype.ext (by
      change (gaussianReal (-c*v) c.toNNReal).map (g ∘ id) = (gaussianReal 0 (a^2).toNNReal).map id
      rw [Function.comp_id,hmap,Measure.map_id])
    exact he ▸ hl.tendsto
  let E n := {ω | 0<L n ω}
  let F n := {ω | ¬∀ i : Fin n,0<v/criticalRate n+s.obs i ω}
  let := nullSingletonClass_gaussianReal (μ:=0) (show (a^2).toNNReal≠0 by
    exact ne_of_gt (Real.toNNReal_pos.mpr ha2))
  have hnull : (gaussianReal 0 (a^2).toNNReal) (frontier (Ioi v))=0 := by
    rw [frontier_Ioi,measure_singleton]
  have hh := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
    hl'.tendsto (E:=Ioi v) (by simpa only [ProbabilityMeasure.coe_mk,Measure.map_id] using hnull)
  simp only [ProbabilityMeasure.coe_mk,Measure.map_id] at hh
  have hh' := (ENNReal.continuousAt_toReal (measure_ne_top (gaussianReal 0 (a^2).toNNReal) (Ioi v))).tendsto.comp hh
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 ((gaussianReal 0 (a^2).toNNReal).real (Ioi v))) := by
    refine (show Tendsto (fun n ↦ ((P.map (fun ω ↦ g (L n ω))) (Ioi v)).toReal) atTop
      (𝓝 ((gaussianReal 0 (a^2).toNNReal).real (Ioi v))) from hh').congr ?_
    intro n
    rw [Measure.map_apply_of_aemeasurable (hl'.forall_aemeasurable n) measurableSet_Ioi,measureReal_def]
    congr 2
    ext ω
    change v<v+a^2*L n ω ↔ 0<L n ω
    rw [lt_add_iff_pos_right,mul_pos_iff_of_pos_left ha2]
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0) := by
    have h := Edge.Gaussian.critical_clearance (edgeLaw ha (by norm_num : (0:ℝ)<2)) s (|v|+1) (by positivity)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ measureReal_nonneg)
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
    apply measureReal_mono
    swap
    · exact measure_ne_top _ _
    intro ω hw
    obtain ⟨i,hi⟩ := not_forall.mp hw
    refine ⟨i,?_⟩
    have h1 : s.obs i ω≤-v/criticalRate n := by rw [neg_div]; linarith only [le_of_not_gt hi]
    exact h1.trans (div_le_div_of_nonneg_right (by linarith [neg_le_abs v]) hr.le)
  have hUnion : Tendsto (fun n ↦ P.real (F n ∪ E n)) atTop
      (𝓝 ((gaussianReal 0 (a^2).toNNReal).real (Ioi v))) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le hE (by simpa using hF.add hE)
    · intro n; exact measureReal_mono subset_union_right
    · intro n; exact measureReal_union_le _ _
  refine hUnion.congr' ?_
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hr : 0<criticalRate n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
  apply congrArg ENNReal.toReal
  apply measure_congr
  have hs : ∀ᵐ ω ∂P,∀ i : Fin n,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (by norm_num : (0:ℝ)<2)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  filter_upwards [hb n (by omega),hs] with ω hm hd
  have h := endpointOracle_root_tail ha (by norm_num : (1:ℝ)<2) (show 0<n by omega)
    (fun i : Fin n ↦ s.obs i ω) hd hm (v/criticalRate n)
  simp only [mem_union,F,E,L,mem_ofPred_eq,div_pos_iff_of_pos_right hr,← Fin.sum_univ_eq_sum_range,
    show (2:ℝ)-1=1 by norm_num,one_div]
  simp only [show (2:ℝ)-1=1 by norm_num,one_div,add_comm (v/criticalRate n)] at h
  simp only [add_comm (v/criticalRate n)]
  rw [← h,div_lt_iff₀ hr]
  change v<b.estimate n ω*criticalRate n ↔ v<criticalRate n*b.estimate n ω
  rw [mul_comm]


/-- Known-nuisance oracle linearization at the critical rate. -/
theorem critical_endpoint_oracle_linearization {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (b : EstimatorSequence Ω ℝ)
    (hb : EndpointOracle s b) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n*b.estimate n ω -
      Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/coefficient a 2)
      atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α:=2) ha
  let r := criticalRate
  let k := coefficient a 2
  have hk : 0<k := (edgeLaw ha (by norm_num : (0:ℝ)<2)).coefficient_pos
  let ν := distanceLaw a 2
  let S n ω := Edge.score ν 2 (r n) n (fun i ↦ s.obs i ω) 0
  let X n ω := r n*b.estimate n ω
  let R0 n := (n:ℝ)*(∫ d,d⁻¹ ∂ν)
  let R1 n ω := ∑ i∈Finset.range n,powerScore a 2 (s.obs i ω+b.estimate n ω)
  let Rem n ω := ((∑ i∈Finset.range n,powerScore a 2 (s.obs i ω))-R0 n)/r n
  have hRem : TendstoInMeasure P Rem atTop (fun _ ↦ 0) := by
    have h := endpoint_mean ha (by norm_num : (1:ℝ)<2)
    norm_num at h
    simpa [Rem,R0,ν,r,h] using critical_remainder ha s
  have hX := boundedInProbability_of_limit (critical_endpoint_oracle_limit ha s b hb)
  have hed := edgeLaw ha (by norm_num : (0:ℝ)<2)
  have hden := edgeDensity ha (by norm_num : (1:ℝ)<2)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K0,hK0,hTail⟩ := hX (η/2) hη2
  let K := K0+1
  have hK : 0<K := by dsimp [K]; linarith
  let M := 2*(k+1)+1
  have hM : 0<M := by dsimp [M]; positivity
  let t := min (1/2:ℝ) (ε*k/(4*(K*M+1)))
  have ht : 0<t := lt_min (by norm_num) (by positivity)
  have htHalf : t≤1/2 := min_le_left _ _
  have htk : t*(K*M+1)≤ε*k/4 := by
    have hh := (le_div_iff₀ (show 0<4*(K*M+1) by positivity)).mp (min_le_right (1/2:ℝ) (ε*k/(4*(K*M+1))))
    linarith
  let Q n ω := (∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(r n)^2
  let Qbad n := {ω | t≤|Q n ω-k|}
  let Clear n := {ω | ∃ i : Fin n,s.obs i ω≤(K/t)/r n}
  let Rbad n := {ω | t≤|Rem n ω|}
  have hQ : Tendsto (fun n ↦ P (Qbad n)) atTop (𝓝 0) := by
    simpa only [Qbad,Q,Real.norm_eq_abs] using
      (tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln hed hden s) t ht)
  have hClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) := by
    have hh := ENNReal.tendsto_ofReal (Edge.Gaussian.critical_clearance hed s (K/t) (div_pos hK ht))
    rw [ENNReal.ofReal_zero] at hh
    exact hh.congr fun n ↦ ENNReal.ofReal_toReal (measure_ne_top _ _)
  have hRbad : Tendsto (fun n ↦ P (Rbad n)) atTop (𝓝 0) := by
    simpa only [Rbad,Real.norm_eq_abs,sub_zero] using (tendstoInMeasure_iff_norm.mp hRem t ht)
  let Bad n := Qbad n ∪ (Clear n ∪ Rbad n)
  have hu {A B : ℕ → Set Ω} (ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0))
      (hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0)) :
      Tendsto (fun n ↦ P (A n ∪ B n)) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa only [zero_add] using ha.add hb) (fun _ ↦ bot_le) (fun n ↦ measure_union_le _ _)
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) := hu hQ (hu hClear hRbad)
  have hlog := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hsmall : Tendsto (fun n : ℕ ↦ 2*k*K*((n:ℝ)/(r n)^2)) atTop (𝓝 0) := by
    refine (show Tendsto (fun n : ℕ ↦ 2*k*K*(Real.log n)⁻¹) atTop (𝓝 0) from
      by simpa only [Pi.inv_apply,Function.comp_apply,mul_zero] using hlog.const_mul (2*k*K)).congr' ?_
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    unfold r criticalRate
    rw [Real.sq_sqrt (mul_nonneg (Nat.cast_nonneg _) (Real.log_pos hn').le)]
    field_simp [show (n:ℝ)≠0 by positivity,(Real.log_pos hn').ne']
  filter_upwards [hTail,hBad.eventually (Iio_mem_nhds hη2),
    hsmall.eventually (Iio_mem_nhds (show 0<ε*k/4 by positivity)),
    eventually_gt_atTop (1:ℕ)] with n htail hbad hsm hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
  have hsup : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := hed.distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hsub : {ω | ε≤‖X n ω-S n ω/k‖} ≤ᵐ[P] ({ω | K0<‖X n ω‖}∪Bad n) := by
    filter_upwards [hb n (by omega),hsup] with ω hw hd
    intro hfail
    by_contra hnot
    have hgood : ω∉Qbad n ∧ ω∉Clear n ∧ ω∉Rbad n := by
      simpa only [Bad,mem_union,not_or] using (show ω∉Bad n from fun h ↦ hnot (Or.inr h))
    have hKx : |X n ω|≤K := (le_of_not_gt (fun h ↦ hnot (Or.inl (by simpa only [mem_ofPred_eq,Real.norm_eq_abs] using h)))) |>.trans (by dsimp [K]; linarith)
    have hB : |b.estimate n ω|≤K/r n := by
      have hh : |r n*b.estimate n ω|≤K := hKx
      rw [abs_mul,abs_of_pos hr] at hh
      exact (le_div_iff₀ hr).mpr (by simpa [mul_comm] using hh)
    obtain ⟨hf,hstation⟩ := endpoint_oracle_stationary ha (by norm_num : (1:ℝ)<2)
      (show 0<n by omega) (fun i ↦ s.obs i ω) (fun i _ ↦ hd i) hw
    have heq (i : ℕ) (hi : i∈Finset.range n) :
        endpointScoreLog (s.obs i ω) (b.estimate n ω,Real.log a,2)=
        (s.obs i ω+b.estimate n ω)⁻¹-powerScore a 2 (s.obs i ω+b.estimate n ω) := by
      have hh := hf i (Finset.mem_range.mp hi)
      have hD : 0<b.estimate n ω+s.obs i ω := hh
      unfold endpointScoreLog
      dsimp only
      rw [show (2:ℝ)-1=1 by norm_num,one_div,
        show (2:ℝ)*(Real.log (b.estimate n ω+s.obs i ω)-Real.log a)=
          Real.log (b.estimate n ω+s.obs i ω)*2-Real.log a*2 by ring,
        Real.exp_sub,← Real.rpow_def_of_pos hD,← Real.rpow_def_of_pos ha,
        Real.rpow_two, Real.rpow_two,critical_powerScore]
      rw [add_comm (s.obs i ω) (b.estimate n ω)]
      field_simp [hD.ne',ha.ne']
      all_goals ring
    have hfit : R1 n ω=∑ i∈Finset.range n,(s.obs i ω+b.estimate n ω)⁻¹ := by
      rw [Finset.sum_congr rfl heq,Finset.sum_sub_distrib] at hstation
      unfold R1
      linarith
    have hClear' (i : ℕ) (hi : i∈Finset.range n) : |b.estimate n ω|≤t*s.obs i ω := by
      have hh : (K/t)/r n<s.obs i ω :=
        lt_of_not_ge (fun h ↦ hgood.2.1 ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)
      apply hB.trans
      rw [← div_right_comm K (r n) t] at hh
      exact ((div_lt_iff₀ ht).mp hh).le.trans_eq (mul_comm _ _)
    have hQ1 : |Q n ω-k|≤t := (lt_of_not_ge hgood.1).le
    have hsec := Triang.secant_square_bound hr ht.le htHalf (fun i _ ↦ hd i) hClear'
    have hcoef : |(∑ i∈Finset.range n,(s.obs i ω*(s.obs i ω+b.estimate n ω))⁻¹)/(r n)^2-k|≤M*t := by
      have hh := abs_sub_le ((∑ i∈Finset.range n,(s.obs i ω*(s.obs i ω+b.estimate n ω))⁻¹)/(r n)^2) (Q n ω) k
      change _≤2*t*Q n ω at hsec
      have hq : Q n ω≤k+1 := by linarith [(abs_le.mp hQ1).2,htHalf]
      have hq' := mul_le_mul_of_nonneg_left hq (show 0≤2*t by positivity)
      dsimp [M]
      nlinarith only [hh,hsec,hQ1,hq']
    have hR : |R1 n ω-R0 n|/r n≤t+2*k*K*((n:ℝ)/(r n)^2) := by
      have hcoef' : 2*(a⁻¹)^2=2*k := by dsimp [k,coefficient]; rw [Real.rpow_two]
      have he : (R1 n ω-R0 n)/r n=Rem n ω+2*k*(n:ℝ)*b.estimate n ω/r n := by
        unfold R1 Rem
        simp_rw [critical_powerScore, hcoef',mul_add,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        ring
      rw [show |R1 n ω-R0 n|/r n=|(R1 n ω-R0 n)/r n| by rw [abs_div,abs_of_pos hr]]
      rw [he]
      have hh := abs_add_le (Rem n ω) (2*k*(n:ℝ)*b.estimate n ω/r n)
      have hR0 : |Rem n ω|≤t := (lt_of_not_ge hgood.2.2).le
      have hR1 : |2*k*(n:ℝ)*b.estimate n ω/r n|≤2*k*K*((n:ℝ)/(r n)^2) := by
        rw [abs_div,abs_of_pos hr,abs_mul,abs_of_nonneg (by positivity : 0≤2*k*(n:ℝ))]
        apply (div_le_iff₀ hr).mpr
        have h := mul_le_mul_of_nonneg_left hB (show 0≤2*k*(n:ℝ) by positivity)
        convert h using 1 <;> field_simp [hr.ne'] <;> ring
      linarith only [hh,hR0,hR1]
    have hlin := Triang.inverse_linearization_point hr hk (z:=b.estimate n ω)
      (S:=S n ω) (R0:=R0 n) (R1:=R1 n ω) (fun i _ ↦ hd i)
      (fun i hi ↦ by linarith only [hf i (Finset.mem_range.mp hi)]) hfit
    have hzero : (R0 n-(∑ i∈Finset.range n,(s.obs i ω)⁻¹))/r n+S n ω=0 := by
      unfold R0 S Edge.score
      simp only [show (2:ℝ)-1=1 by norm_num,one_mul,add_zero,mul_inv,← Finset.mul_sum]
      ring
    rw [hzero,abs_zero,add_zero] at hlin
    have hbound := mul_le_mul hKx hcoef (abs_nonneg _) hK.le
    have hfail' : ε≤|X n ω-S n ω/k| := by simpa only [Real.norm_eq_abs] using hfail
    have hh := (le_div_iff₀ hk).mp hlin
    nlinarith only [hh,hbound,hR,hsm,htk,mul_le_mul_of_nonneg_right hfail' hk.le,hε,hk]
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add htail hbad)


theorem critical_density_slope {a : ℝ} (ha : 0<a) :
    Tendsto (fun d ↦ distanceDensity a 2 d/d) (𝓝[>] 0) (𝓝 (2/a^2)) := by
  have h := (edgeDensity ha (by norm_num : (1:ℝ)<2)).asymptotic.const_mul (2/a^2)
  rw [mul_one] at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  have hd0 : 0<d := hd
  simp only [coefficient,Real.rpow_two,show (2:ℝ)-1=1 by norm_num,Real.rpow_one]
  field_simp [ha.ne',hd0.ne']

end Asymptotics.Endpoint.GEV
end
