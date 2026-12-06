module
public import Asymptotics.Families.ExpWeibullInverseSeam
public import Asymptotics.Families.ExpWeibullStripConfine
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.LeftEWConfine
open WeibullClan ExpWeibull
open GenGamma (spike spike_measurable)

noncomputable def reference (q : ℝ × ℝ) : Measure ℝ :=
  volume.withDensity (fun y ↦ ENNReal.ofReal (exp (inverseLog y q)))

theorem reference_probability {q : ℝ × ℝ} (hq : q∈inverseDomain) :
    IsProbabilityMeasure (reference q) := by
  constructor
  rw [reference,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (inverseLog_integrable hq)
      (ae_of_all _ fun _ ↦ (exp_pos _).le),inverseLog_integral hq,ENNReal.ofReal_one]

theorem reference_upper {q : ℝ × ℝ} (hq : q∈inverseDomain) (y : ℝ) :
    inverseLog y q≤log q.1 :=
  (inverseLog_upper hq y).trans (by have hk : 0<q.1 := hq; nlinarith [mul_nonneg hk.le (abs_nonneg (y-q.2))])

theorem reference_entropy {q : ℝ × ℝ} (hq : q∈inverseDomain) :
    Integrable (fun y ↦ inverseLog y q) (reference q) :=
  concave_log_entropy_integrable (inverseLog_concave q) (inverseLog_continuous q)
    (inverseLog_integrable hq) (reference_upper hq)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem large_shape_expected {p : ℝ × ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) (T : ℝ) :
    ∃ n≥2, ∃ B>0, ∃ g : (Fin n → ℝ) → ℝ, Measurable g ∧
      Integrable g (Measure.pi fun _ : Fin n ↦ reference p) ∧
      (∀ᵐ y ∂(Measure.pi fun _ : Fin n ↦ reference p),
        ∀ q∈chartDomain, B<q.1 → (∑ i,ExpWeibull.logChartDensity (y i) q)/n≤g y) ∧
      (∫ y,g y ∂(Measure.pi fun _ : Fin n ↦ reference p))<T := by
  let ν := reference p
  letI : IsProbabilityMeasure ν := reference_probability hp
  have hν (x : ℝ) : ν {x}=0 := by
    unfold ν reference
    exact withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable (fun x : ℝ × ℝ ↦ spike (x.2-x.1)) (ν.prod ν) :=
    NIGDistinctEscape.pair_spike_integrable (inverseLog_continuous p).measurable.exp
      (fun x ↦ (exp_pos _).le) (fun y ↦ exp_le_exp.mpr (reference_upper hp y)) rfl
  have hinterval {a b : ℝ} (h : a<b) : 0<ν (Ioo a b) :=
    density_interval_pos (inverseLog_continuous p).measurable h
  have hbad := upperTrace_bad_tendsto s
    (fun a ↦ (hinterval (show a<a+1 by linarith)).trans_le
      (measure_mono (fun _ hx ↦ hx.1)))
    ((hinterval (show (-1:ℝ)<0 by norm_num)).trans_le
      (measure_mono (fun _ hx ↦ hx.2.le))) (T-2)
  exact expected_large_shape_envelope (domain:=chartDomain) (b:=fun q ↦ q.1)
    (L:=ExpWeibull.logChartDensity) (fun q hq ↦ hq.1)
    (fun q hq ↦ ExpWeibull.logChartDensity_concave hq.2.le)
    (fun q _ ↦ ExpWeibull.logChartDensity_continuous q)
    (fun q hq ↦ ExpWeibull.logChartDensity_integrable hq.1 hq.2)
    (fun q hq ↦ ExpWeibull.logChartDensity_integral hq.1 hq.2)
    expweibull_chart_continuousOn hν hsp upperTrace upperTrace_measurable T hbad
    expweibull_large_shape_trace


noncomputable def comparison (p : ℝ × ℝ) (y : ℝ) (q : ExpWeibull.Param) :=
  if q.1=0 then inverseLog y p else logChartDensity y q

theorem comparison_candidate (p : ℝ × ℝ) (y : ℝ) {q : ExpWeibull.Param}
    (hq : q∈chartDomain) : comparison p y q=logChartDensity y q := by
  simp [comparison,hq.1.ne']

theorem large_shape_excludes {p : ℝ × ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) :
    ∃ B>0, ∃ δ>0, Excludes P (meanGap s (comparison p) (0,0,0))
      (chartDomain ∩ {q | B<q.1}) δ := by
  letI := reference_probability hp
  obtain ⟨n,hn,B,hB,g,hg,hgi,hbound,hgap⟩ :=
    large_shape_expected hp s (∫ y,inverseLog y p ∂reference p)
  have hnR : (0:ℝ)<n := by exact_mod_cast (show 0<n by omega)
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope s (show 0<n by omega)
    (show Measurable (fun y ↦ comparison p y (0,0,0)) by simpa [comparison] using (inverseLog_continuous p).measurable)
    (show Integrable (fun y ↦ comparison p y (0,0,0)) (reference p) by simpa [comparison] using reference_entropy hp)
    (hg.const_mul (n:ℝ)) (hgi.const_mul (n:ℝ)) ?_ ?_
  · filter_upwards [hbound] with y hy q hq
    unfold finLogLikelihood
    simp_rw [comparison_candidate p _ hq.1]
    have H := (div_le_iff₀ hnR).mp (hy q hq.1 hq.2)
    linarith
  · rw [integral_const_mul]
    simpa [comparison] using mul_lt_mul_of_pos_left hgap hnR

theorem bounded_shape_confines {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : ℝ × ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) {a B : ℝ} (ha : 0<a) :
    ∃ K : Set Param, IsCompact K ∧ K⊆WeibullClan.chartDomain ∧
      ∃ δ>0, Excludes P (meanGap s (comparison p) (0,0,0))
        ({q∈WeibullClan.chartDomain | a≤q.1 ∧ q.1≤B} \ K) δ := by
  let ν := reference p
  letI : IsProbabilityMeasure ν := reference_probability hp
  let μ := Measure.pi (fun _ : Fin 2 ↦ ν)
  let D := {q∈WeibullClan.chartDomain | a≤q.1 ∧ q.1≤B}
  let T := ∫ y,inverseLog y p ∂ν
  let M := 2*(T-1)
  let score (q : Param) := 1+|q.2.1|+q.2.2+(q.2.2)⁻¹
  let L (y : Fin 2 → ℝ) (q : Param) := ∑ i,logChartDensity (y i) q
  let f (x : ℝ × ℝ) := GenGamma.spike (x.2-x.1)
  let upper (y : Fin 2 → ℝ) := 2*pairAverage f y
  have hν (x : ℝ) : ν {x}=0 := withDensity_absolutelyContinuous volume _ (measure_singleton x)
  have hsp : Integrable f (ν.prod ν) :=
    NIGDistinctEscape.pair_spike_integrable (inverseLog_continuous p).measurable.exp
      (fun x ↦ (exp_pos _).le) (fun y ↦ exp_le_exp.mpr (reference_upper hp y)) rfl
  have hf : Measurable f := GenGamma.spike_measurable.comp (measurable_snd.sub measurable_fst)
  have hui : Integrable upper μ := (pairAverage_integrable hf hsp).const_mul 2
  have hbound : ∀ᵐ y ∂μ,∀ q∈D, L y q≤upper y := by
    filter_upwards [block_ae_injective (n:=2) hν] with y hy
    intro q hq
    have H := concave_log_block_bound (logChartDensity_concave hq.1.2.le)
      (logChartDensity_continuous q) (logChartDensity_integrable hq.1.1 hq.1.2)
      (logChartDensity_integral hq.1.1 hq.1.2) (by decide : 2≤2) y hy
    unfold L upper pairAverage f at *
    norm_num at *
    linarith
  have hscore (q : Param) (hq : q∈D) : 0<score q := by
    unfold score
    have hc := hq.1.2
    positivity
  have hlim : ∀ᵐ y ∂μ,∀ ε>0,∃ W∈𝓝 (0:ℝ),
      ∀ q∈D∩(fun q ↦ (score q)⁻¹) ⁻¹' W,L y q≤M+ε := by
    filter_upwards [block_ae_injective (n:=2) hν] with y hy
    intro ε hε
    obtain ⟨R,hR,H⟩ := strip_superlevel_bounded (by decide : 2≤2) y hy ha M
    refine ⟨Iio R⁻¹,Iio_mem_nhds (inv_pos.mpr hR),?_⟩
    intro q hq
    by_contra! hh
    have H' := H q hq.1.1 hq.1.2.1 hq.1.2.2 (by change M≤L y q; linarith)
    change score q≤R at H'
    have hs : (score q)⁻¹<R⁻¹ := hq.2
    exact (not_lt_of_ge H') ((inv_lt_inv₀ (hscore q hq.1) hR).mp hs)
  have hme (q : Param) (_ : q∈D) : Measurable (fun y ↦ L y q) :=
    Finset.measurable_fun_sum _ fun i _ ↦ (logChartDensity_continuous q).measurable.comp (measurable_pi_apply i)
  have hce (y : Fin 2 → ℝ) : ContinuousOn (L y) D :=
    continuousOn_finsetSum _ fun i _ ↦ (expweibull_chart_continuousOn (y i)).mono (fun q hq ↦ hq.1)
  have hgap : (∫ _ : Fin 2 → ℝ,M ∂μ)<2*T := by
    rw [integral_const]
    simp [Measure.real,M]
  obtain ⟨W,g,hW,hW0,hgm,hgi,hgb,hg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=μ) (domain:=D) (embed:=fun q ↦ (score q)⁻¹)
      hme hce measurable_const (integrable_const M) hui hbound hlim hgap
  obtain ⟨r,hr,hrW⟩ := Metric.isOpen_iff.mp hW 0 hW0
  let R := max 1 (r⁻¹)
  let K := Icc a B ×ˢ (Icc (-R) R ×ˢ Icc (R⁻¹) R)
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hKD : K⊆WeibullClan.chartDomain := fun q hq ↦
    ⟨ha.trans_le hq.1.1,(inv_pos.mpr hR).trans_le hq.2.2.1⟩
  have hbig (q : Param) (hq : q∈D \ K) : R<score q := by
    by_contra! h
    have hc := hq.1.1.2
    have hn := inv_nonneg.mpr hc.le
    have habs : |q.2.1|≤R := by unfold score at h; linarith
    have hcR : q.2.2≤R := by unfold score at h; linarith [abs_nonneg q.2.1]
    have hcInv : (q.2.2)⁻¹≤R := by unfold score at h; linarith [abs_nonneg q.2.1]
    have hclo : R⁻¹≤q.2.2 := by
      have H := (inv_le_inv₀ hR (inv_pos.mpr hc)).mpr hcInv
      simpa using H
    exact hq.2 ⟨hq.1.2,abs_le.mp habs,⟨hclo,hcR⟩⟩
  refine ⟨K,hK,hKD,?_⟩
  apply excludes_of_block_envelope s (by decide : 0<2) (show Measurable (fun y ↦ comparison p y (0,0,0)) by simpa [comparison] using (inverseLog_continuous p).measurable)
    (show Integrable (fun y ↦ comparison p y (0,0,0)) ν by simpa [comparison] using reference_entropy hp) hgm hgi ?_ ?_
  · filter_upwards [hgb] with y hy
    intro q hq
    unfold finLogLikelihood
    simp_rw [comparison_candidate p _ hq.1.1]
    apply hy q
    refine ⟨hq.1,hrW ?_⟩
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr (hscore q hq.1))]
    have H := (le_max_right 1 r⁻¹).trans_lt (hbig q hq)
    have H' := (inv_lt_inv₀ (hscore q hq.1) (inv_pos.mpr hr)).mpr H
    simpa using H'
  · simpa [comparison,T] using hg


/-- Every compact collection of finite EW competitors has a strictly
inferior empirical mean criterion at the inverse-Weibull truth. -/
theorem compact_separation {p : ℝ × ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) (K : Set ExpWeibull.Param) (hK : IsCompact K)
    (hKD : K⊆chartDomain) :
    ∃ δ>0, Excludes P (meanGap s (comparison p) (0,0,0)) K δ := by
  letI := reference_probability hp
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=fun q : ExpWeibull.Param ↦ q.1*q.2.2)
    (by fun_prop : Continuous fun q : ExpWeibull.Param ↦ q.1*q.2.2).continuousOn
  have hupper (y : ℝ) (q : ExpWeibull.Param) (hq : q∈K) : logChartDensity y q≤log (max 1 B) := by
    have h := logChartDensity_upper (hKD hq).2 y
    rw [← log_mul (hKD hq).1.ne' (hKD hq).2.ne'] at h
    exact h.trans (log_le_log (mul_pos (hKD hq).1 (hKD hq).2)
      ((hB ⟨q,hq,rfl⟩).trans (le_max_right _ _)))
  apply compact_excludes s hK (subset_rfl : K⊆K)
    (show Measurable (fun y ↦ comparison p y (0,0,0)) by simpa [comparison] using (inverseLog_continuous p).measurable)
    (show Integrable (fun y ↦ comparison p y (0,0,0)) (reference p) by simpa [comparison] using reference_entropy hp)
  intro q hq
  have hqD := hKD hq
  obtain ⟨f,hfm,hfi,hfb,hgap⟩ := strict_kl_floor (inverseLog_continuous p) (logChartDensity_continuous q)
    (by obtain ⟨y,hy⟩ := inverseLog_ne_truth hqD hp; exact ⟨y,Ne.symm hy⟩)
    (inverseLog_integrable hp) (inverseLog_integral hp)
    (logChartDensity_integrable hqD.1 hqD.2) (logChartDensity_integral hqD.1 hqD.2)
    (reference_entropy hp)
  have hparam (x : ℝ) : ContinuousOn (comparison p x) K :=
    ((expweibull_chart_continuousOn x).mono hKD).congr (fun z hz ↦ comparison_candidate p x (hKD hz))
  apply exists_integrable_neighborhood_envelope (domain:=K) (embed:=id)
    (fun q hq ↦ by simpa only [comparison_candidate p _ (hKD hq)] using (logChartDensity_continuous q).measurable)
    hparam hfm (show Integrable f (reference p) from hfi) (integrable_const (log (max 1 B)))
    (ae_of_all _ fun x q hq ↦ by rw [comparison_candidate p x (hKD hq)]; exact hupper x q hq)
    ?_ (by simpa [comparison,reference] using hgap)
  apply ae_of_all
  intro x ε hε
  have H := hparam x q hq
  have h : ∀ᶠ z in 𝓝[K] q, comparison p x z<f x+ε :=
    H.eventually (Iio_mem_nhds (by rw [comparison_candidate p x hqD]; linarith [hfb x]))
  refine ⟨{z | z∈K → comparison p x z<f x+ε},eventually_nhdsWithin_iff.mp h,?_⟩
  exact fun z hz ↦ (hz.2 hz.1).le

/-- At inverse-Weibull truth every competitor with shape bounded away
from zero is uniformly separated, including divergent nuisances. -/
theorem nonseam_excludes {p : ℝ × ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) {a : ℝ} (ha : 0<a) :
    ∃ δ>0, Excludes P (meanGap s (comparison p) (0,0,0))
      (chartDomain∩{q | a≤q.1}) δ := by
  obtain ⟨B,hB,d,hd,hE⟩ := large_shape_excludes hp s
  obtain ⟨K,hK,hKD,e,he,hF⟩ := bounded_shape_confines hp s (B:=B) ha
  obtain ⟨c,hc,hG⟩ := compact_separation hp s K hK hKD
  refine ⟨min (min d e) c,lt_min (lt_min hd he) hc,
    ((hE.union hF).union hG).mono ?_ le_rfl⟩
  intro q hq
  by_cases hqK : q∈K
  · exact Or.inr hqK
  · apply Or.inl
    by_cases hlarge : B<q.1
    · exact Or.inl ⟨hq.1,hlarge⟩
    · exact Or.inr ⟨⟨hq.1,hq.2,le_of_not_gt hlarge⟩,hqK⟩

#print axioms nonseam_excludes

/-- Every exact finite maximizer dominates the inverse truth trace,
because the actual EW family approaches that trace. -/
theorem dominates_inverse {n : ℕ} (y : Fin n→ℝ) {p : ℝ×ℝ} (hp : p∈inverseDomain)
    {q : ExpWeibull.Param}
    (hm : IsMaxOn (fun q ↦ ∑ i,logChartDensity (y i) q) chartDomain q) :
    (∑ i,inverseLog (y i) p)≤∑ i,logChartDensity (y i) q := by
  let f (t : ℝ) : EuclideanSpace ℝ (Fin 3) := WithLp.toLp 2 ![p.1,p.2,t]
  have hf : Continuous f := by unfold f; fun_prop
  have he : f 0=ExpWeibullInverseFace.truth p.1 p.2 := rfl
  have hk : 0<p.1 := hp
  have ht (i : Fin n) : Tendsto (fun t : ℝ ↦ ExpWeibullInverseFace.extLog (y i) (f t))
      (𝓝[>] 0) (𝓝 (inverseLog (y i) p)) := by
    have H := ((ExpWeibullInverseFace.extLog_smooth (p:=f 0) (by exact hk) (y i)).continuousAt.tendsto.comp
      (hf.continuousAt.tendsto : Tendsto f (𝓝 0) (𝓝 (f 0))))
    have hval : ExpWeibullInverseFace.extLog (y i) (f 0)=inverseLog (y i) p := by
      rw [he,ExpWeibullInverseFace.extLog_face rfl]
      rfl
    rw [hval] at H
    exact H.mono_left nhdsWithin_le_nhds
  apply le_of_tendsto (tendsto_finsetSum Finset.univ (fun i _ ↦ ht i))
  filter_upwards [self_mem_nhdsWithin] with t (ht : 0<t)
  have hdom : f t∈ExpWeibullInverseFace.domain := ⟨hk,ht.le⟩
  have hpos : 0<(f t) 2 := ht
  simp_rw [ExpWeibullInverseFace.extLog_interior hdom hpos]
  exact hm (ExpWeibullInverseFace.toChart_mem hdom hpos)

/-- Global finite EW maximizers at the inverse-Weibull truth must
enter the small-shape collar in probability. This does not yet
identify the effective inverse rate and log scale inside the collar. -/
theorem shape_consistent {p : ℝ×ℝ} (hp : p∈inverseDomain)
    (s : IIDSample P (reference p)) (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : MaximizesInProbability s logChartDensity chartDomain m) :
    TendstoInMeasure P (fun n w ↦ (m.estimate n w).1) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,G,hG,hbound⟩ := nonseam_excludes hp s hε
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈chartDomain ∧
      IsMaxOn (sampleLogLikelihood s logChartDensity n w) chartDomain (m.estimate n w)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun n ↦ P (G n)ᶜ+P (F n)ᶜ) atTop (𝓝 0) by simpa using hG.add hF)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply le_trans _ (measure_union_le (G n)ᶜ (F n)ᶜ)
  apply measure_mono
  intro w hw
  by_contra! hh
  have hg : w∈G n := by exact of_not_not (fun h ↦ hh (Or.inl h))
  have hf : w∈F n := by exact of_not_not (fun h ↦ hh (Or.inr h))
  have hdom : m.estimate n w∈chartDomain := hf.1
  have hshape : ε≤(m.estimate n w).1 := by
    simpa [Real.dist_eq,abs_of_pos hdom.1] using hw
  have hgap := hbound n w hg _ ⟨hdom,hshape⟩
  have H := dominates_inverse (fun i : Fin n ↦ s.obs i w) hp
    (show IsMaxOn (fun q ↦ ∑ i : Fin n,logChartDensity (s.obs i w) q) chartDomain (m.estimate n w) by
      intro z hz
      have H := hf.2 hz
      change sampleLogLikelihood s logChartDensity n w z≤sampleLogLikelihood s logChartDensity n w (m.estimate n w) at H
      change (∑ i : Fin n,logChartDensity (s.obs i w) z)≤∑ i : Fin n,logChartDensity (s.obs i w) (m.estimate n w)
      simpa only [sampleLogLikelihood_eq_fin,finLogLikelihood] using H)
  have hnon : meanGap s (comparison p) (0,0,0) n w (m.estimate n w)≤0 := by
    unfold meanGap empiricalMean
    apply sub_nonpos.mpr
    simp_rw [comparison_candidate p _ hdom]
    simp only [comparison,ite_true]
    simp only [smul_eq_mul]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    rw [Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ inverseLog (s.obs i w) p)] at H
    rw [Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ logChartDensity (s.obs i w) (m.estimate n w))] at H
    exact H
  linarith

#print axioms shape_consistent
end Asymptotics.LeftEWConfine
