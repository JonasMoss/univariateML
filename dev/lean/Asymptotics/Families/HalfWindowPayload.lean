module
public import Asymptotics.Families.RateupApproxArgmax
public import Asymptotics.Families.RateupMarkedArgmax
import Mathlib.Topology.ContinuousMap.SecondCountableSpace

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfWindowPayload

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

section Global
variable {E : Type*} [NormedAddCommGroup E] [ProperSpace E] [SecondCountableTopology E]
  [MeasurableSpace E] [BorelSpace E]

/-- Vector extension of RateupWindowArgmax.limit_of_windows. Allow
windows at arbitrarily chosen cofinal radii and retain all fitted
coordinates in the window statistic. -/
theorem vector_limit_of_windows (X : ℕ→Ω→E) (hm : ∀ n, AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (Y : ℝ→ℕ→Ω→E) (Q : ℝ→ProbabilityMeasure E)
    (hY : ∀ R>0, TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure E))
    (happrox : ∀ ε>0, ∀ᶠ R : ℝ in atTop, ∀ᶠ n : ℕ in atTop,
      P {w | X n w≠Y R n w}≤ENNReal.ofReal ε) :
    ∃ L : ProbabilityMeasure E, TendstoInDistribution X atTop id (fun _ ↦ P) (L : Measure E) ∧
      Tendsto Q atTop (𝓝 L) := by
  let μ (n : ℕ) : ProbabilityMeasure E := ⟨P.map (X n),inferInstance⟩
  have hT : IsTightMeasureSet (range (fun n ↦ (μ n : Measure E))) := by
    apply isTightMeasureSet_range_of_tendsto_limsup_measure_norm_gt
    rw [tendsto_order]
    refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
    intro η hη
    let e := min 1 η/2
    have he : 0<e := ENNReal.div_pos (lt_min one_pos hη).ne' (by norm_num)
    obtain ⟨R,hR,hRt⟩ := ht e he
    filter_upwards [eventually_ge_atTop R] with r hr
    refine (limsup_le_of_le (a:=e) (by isBoundedDefault) ?_).trans_lt ?_
    · filter_upwards [hRt] with n hn
      change (P.map (X n)) {x | r<‖x‖}≤e
      rw [Measure.map_apply_of_aemeasurable (hm n) (isOpen_lt continuous_const continuous_norm).measurableSet]
      exact (measure_mono fun w hw ↦ hr.trans_lt hw).trans hn.le
    · have hle : min 1 η≤η := min_le_right _ _
      exact (ENNReal.half_lt_self (lt_min one_pos hη).ne' ((min_le_left (1:ℝ≥0∞) η).trans_lt (by norm_num)).ne).trans_le hle
  let K := closure (range μ)
  have hK : IsCompact K := by
    apply isCompact_closure_of_isTightMeasureSet
    convert hT using 1
    ext x; constructor
    · rintro ⟨u,⟨n,rfl⟩,rfl⟩; exact ⟨n,rfl⟩
    · rintro ⟨n,rfl⟩; exact ⟨μ n,⟨n,rfl⟩,rfl⟩
  have hmem : ∀ᶠ n in atTop, μ n∈K := Eventually.of_forall fun n ↦ subset_closure (mem_range_self n)
  obtain ⟨L,_,hL⟩ := hK.exists_mapClusterPt_of_frequently hmem.frequently
  have htest (f : BoundedContinuousFunction E ℝ) (ε : ℝ) (hε : 0<ε) :
      ∀ᶠ R : ℝ in atTop, ∀ᶠ n : ℕ in atTop,
        |(∫ x,f x ∂(μ n : Measure E))-(∫ x,f x ∂(Q R : Measure E))|≤ε := by
    let δ := ε/(4*(‖f‖+1))
    have hδ : 0<δ := by dsimp [δ]; positivity
    filter_upwards [happrox δ hδ,eventually_gt_atTop (0:ℝ)] with R hR hR'
    have hlim := (ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp (hY R hR').tendsto) f
    have hlim' : Tendsto (fun n ↦ ∫ w,f (Y R n w) ∂P) atTop (𝓝 (∫ x,f x ∂(Q R : Measure E))) := by
      simpa only [ProbabilityMeasure.coe_mk,Measure.map_id,
        integral_map ((hY R hR').forall_aemeasurable _) f.continuous.aestronglyMeasurable] using hlim
    filter_upwards [hR,Metric.tendsto_nhds.mp hlim' (ε/2) (half_pos hε)] with n hn hn'
    let A := {w | X n w≠Y R n w}
    have hXm : AEStronglyMeasurable (fun w ↦ f (X n w)) P :=
      f.continuous.measurable.comp_aemeasurable (hm n) |>.aestronglyMeasurable
    have hYm : AEStronglyMeasurable (fun w ↦ f (Y R n w)) P :=
      f.continuous.measurable.comp_aemeasurable ((hY R hR').forall_aemeasurable n) |>.aestronglyMeasurable
    have hi : Integrable (fun w ↦ f (X n w)) P :=
      Integrable.of_bound hXm ‖f‖ (ae_of_all _ fun w ↦ f.norm_coe_le_norm _)
    have hj : Integrable (fun w ↦ f (Y R n w)) P :=
      Integrable.of_bound hYm ‖f‖ (ae_of_all _ fun w ↦ f.norm_coe_le_norm _)
    have hA : NullMeasurableSet A P :=
      (nullMeasurableSet_eq_fun (hm n) ((hY R hR').forall_aemeasurable n)).compl
    have hdiff : |(∫ w,f (X n w) ∂P)-(∫ w,f (Y R n w) ∂P)|≤2*‖f‖*δ := by
      rw [← integral_sub hi hj]
      refine (abs_integral_le_integral_abs).trans ?_
      have hbound : ∀ w, |f (X n w)-f (Y R n w)|≤ A.indicator (fun _ ↦ 2*‖f‖) w := by
        intro w
        by_cases hw : w∈A
        · rw [indicator_of_mem hw]
          exact (abs_sub _ _).trans (by
            have h1 := f.norm_coe_le_norm (X n w)
            have h2 := f.norm_coe_le_norm (Y R n w)
            rw [Real.norm_eq_abs] at h1 h2
            linarith)
        · rw [indicator_of_notMem hw]
          have hh : X n w=Y R n w := not_not.mp hw
          simp [hh]
      refine (integral_mono (hi.sub hj).abs ((integrable_const _).indicator₀ hA) hbound).trans ?_
      rw [integral_indicator₀ hA, setIntegral_const,smul_eq_mul]
      have hmeasure : P.real A≤δ := by
        exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top hn).trans_eq (ENNReal.toReal_ofReal hδ.le)
      nlinarith [mul_le_mul_of_nonneg_right hmeasure (show 0≤2*‖f‖ by positivity)]
    have hsmall : 2*‖f‖*δ≤ε/2 := by
      dsimp [δ]
      rw [← mul_div_assoc]
      apply (div_le_iff₀ (by positivity)).mpr
      nlinarith [norm_nonneg f]
    change |(∫ x,f x ∂(P.map (X n)))-(∫ x,f x ∂(Q R : Measure E))|≤ε
    rw [integral_map (hm n) f.continuous.aestronglyMeasurable]
    rw [Real.dist_eq] at hn'
    exact (abs_sub_le _ _ _).trans (by linarith)
  have htest_limit (L' : ProbabilityMeasure E) (hL' : MapClusterPt L' atTop μ)
      (f : BoundedContinuousFunction E ℝ) : Tendsto (fun R ↦ ∫ x,f x ∂(Q R : Measure E)) atTop
        (𝓝 (∫ x,f x ∂(L' : Measure E))) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [htest f (ε/2) (half_pos hε)] with R hR
    have hclosed : IsClosed {m : ProbabilityMeasure E |
        |(∫ x,f x ∂(m : Measure E))-(∫ x,f x ∂(Q R : Measure E))|≤ε/2} := by
      exact isClosed_le ((ProbabilityMeasure.continuous_integral_boundedContinuousFunction f).sub continuous_const).abs continuous_const
    have hmem' : L'∈{m : ProbabilityMeasure E |
        |(∫ x,f x ∂(m : Measure E))-(∫ x,f x ∂(Q R : Measure E))|≤ε/2} :=
      hclosed.mem_of_mapClusterPt hL' hR
    rw [Real.dist_eq,abs_sub_comm]
    exact (show |(∫ x,f x ∂(L' : Measure E))-(∫ x,f x ∂(Q R : Measure E))|≤ε/2 from hmem').trans_lt (half_lt_self hε)
  have hQL : Tendsto Q atTop (𝓝 L) :=
    ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr (htest_limit L hL)
  refine ⟨L,⟨hm,aemeasurable_id,?_⟩,hQL⟩
  have hμ : Tendsto μ atTop (𝓝 L) := hK.tendsto_nhds_of_unique_mapClusterPt hmem (fun L' _ hL' ↦
    tendsto_nhds_unique (ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr (htest_limit L' hL')) hQL)
  have he : (⟨(L : Measure E).map id,inferInstance⟩ : ProbabilityMeasure E)=L := by apply Subtype.ext; simp
  rw [he]
  exact hμ

end Global

section Compact
variable {T E : Type*} [MetricSpace T] [CompactSpace T] [SecondCountableTopology T]
  [MeasurableSpace T] [BorelSpace T]
  [NormedAddCommGroup E] [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]
  {Q : Measure E} [IsProbabilityMeasure Q]

/-- Portmanteau argmax with a full payload. This is the same closed
projection argument as RateupMarkedArgmax.marked_compact_argmax_limit,
retaining the path itself as well as a bulk statistic. -/
theorem exact_payload_limit (F : ℕ→Ω→C(T,ℝ)) (Z : ℕ→Ω→E)
    (G : E→C(T,ℝ)) (hG : Continuous G)
    (hF : TendstoInDistribution (fun n w ↦ (F n w,Z n w)) atTop (fun z ↦ (G z,z)) (fun _ ↦ P) Q)
    (a : ℕ→Ω→T) (b : E→T) (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (F n w:T→ℝ) univ (a n w)}) atTop (𝓝 0))
    (hu : ∀ᵐ z ∂Q,∀ t : T,IsMaxOn (G z:T→ℝ) univ t→t=b z) :
    TendstoInDistribution (fun n w ↦ (a n w,Z n w)) atTop (fun z ↦ (b z,z)) (fun _ ↦ P) Q := by
  have hz (n : ℕ) : AEMeasurable (Z n) P := measurable_snd.comp_aemeasurable (hF.forall_aemeasurable n)
  have hb' : Measurable (fun z : E ↦ (b z,z)) := hb.prodMk measurable_id
  refine ⟨fun n ↦ (ha n).prodMk (hz n),hb'.aemeasurable,?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro C hC
  let A : Set (C(T,ℝ)×E) := {z | ∃ t : T,(t,z.2)∈C ∧ IsMaxOn (z.1:T→ℝ) univ t}
  let B : Set ((C(T,ℝ)×E)×T) := {z | (z.2,z.1.2)∈C ∧ IsMaxOn (z.1.1:T→ℝ) univ z.2}
  have hB : IsClosed B := by
    have he : B = (fun z : (C(T,ℝ)×E)×T ↦ (z.2,z.1.2)) ⁻¹' C ∩
        ⋂ t : T,{z : (C(T,ℝ)×E)×T | z.1.1 t≤z.1.1 z.2} := by
      ext z
      simp [B,isMaxOn_iff]
    rw [he]
    exact (hC.preimage (continuous_snd.prodMk continuous_fst.snd)).inter
      (isClosed_iInter fun t ↦ isClosed_le ((continuous_eval_const t).comp continuous_fst.fst)
        (continuous_eval.comp (continuous_fst.fst.prodMk continuous_snd)))
  have hA : IsClosed A := by
    have he : A=Prod.fst '' B := by
      ext z
      constructor
      · rintro ⟨t,ht,hm⟩
        exact ⟨(z,t),⟨ht,hm⟩,rfl⟩
      · rintro ⟨⟨z,t⟩,⟨ht,hm⟩,rfl⟩
        exact ⟨t,ht,hm⟩
    rw [he]
    exact isClosedMap_fst_of_compactSpace B hB
  have hlim : (Q.map (fun z ↦ (G z,z))) A≤Q.map (fun z ↦ (b z,z)) C := by
    have hGm : Measurable (fun z : E ↦ (G z,z)) := hG.measurable.prodMk measurable_id
    rw [Measure.map_apply hGm hA.measurableSet,Measure.map_apply hb' hC.measurableSet]
    apply measure_mono_ae
    filter_upwards [hu] with z hz
    rintro ⟨t,ht,hmax⟩
    change (b z,z)∈C
    rwa [← hz t hmax]
  have hineq (n : ℕ) : (P.map (fun w ↦ (a n w,Z n w))) C≤
      (P.map (fun w ↦ (F n w,Z n w))) A+P {w | ¬IsMaxOn (F n w:T→ℝ) univ (a n w)} := by
    rw [Measure.map_apply_of_aemeasurable ((ha n).prodMk (hz n)) hC.measurableSet,
      Measure.map_apply_of_aemeasurable (hF.forall_aemeasurable n) hA.measurableSet]
    refine (measure_mono (t:=(fun w ↦ (F n w,Z n w)) ⁻¹' A ∪ {w | ¬IsMaxOn (F n w:T→ℝ) univ (a n w)}) ?_).trans (measure_union_le _ _)
    intro w hw
    by_cases h : IsMaxOn (F n w:T→ℝ) univ (a n w)
    · exact Or.inl ⟨a n w,hw,h⟩
    · exact Or.inr h
  have H := limsup_le_limsup (f:=atTop) (Eventually.of_forall hineq)
  change _ ≤ limsup ((fun n ↦ (P.map (fun w ↦ (F n w,Z n w))) A)+(fun n ↦ P {w | ¬IsMaxOn (F n w:T→ℝ) univ (a n w)})) atTop at H
  rw [ENNReal.limsup_add_of_right_tendsto_zero hm] at H
  have h := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hF.tendsto hA
  exact H.trans (h.trans hlim)

/-- Use the existing RateupApproxArgmax clipping lemma while retaining
the payload in the limit, e.g. edge path and independent bulk score. -/
theorem approx_payload_limit (Z : ℕ→Ω→E) (G : E→C(T,ℝ)) (hG : Continuous G)
    (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) Q)
    (a : ℕ→Ω→T) (b : E→T) (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hmax : ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : T,G (Z n w) (a n w)+ε<G (Z n w) t}) atTop (𝓝 0))
    (hu : ∀ᵐ z ∂Q,∀ t : T,IsMaxOn (G z:T→ℝ) univ t→t=b z) :
    TendstoInDistribution (fun n w ↦ (a n w,Z n w)) atTop (fun z ↦ (b z,z)) (fun _ ↦ P) Q := by
  let F (n : ℕ) (w : Ω) := RateupApproxArgmax.clip (G (Z n w)) (a n w)
  have hFm (n : ℕ) : AEMeasurable (F n) P :=
    RateupApproxArgmax.clip_continuous.measurable.comp_aemeasurable
      ((hG.measurable.comp_aemeasurable (hZ.forall_aemeasurable n)).prodMk (ha n))
  have hF := hZ.continuous_comp (g:=fun z ↦ (G z,z)) (hG.prodMk continuous_id)
  have herror : TendstoInMeasure P (fun n w ↦ (F n w,Z n w)-(G (Z n w),Z n w)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax (ε/2) (half_pos hε))
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    by_contra! hbad
    have H := RateupApproxArgmax.clip_error (G (Z n w)) (a n w) (half_pos hε).le
      (fun t ↦ le_of_not_gt (fun h ↦ hbad ⟨t,h⟩))
    change ε≤‖(F n w,Z n w)-(G (Z n w),Z n w)-0‖ at hw
    simp [Prod.norm_def] at hw
    exact (not_le_of_gt (half_lt_self hε)) (hw.trans H)
  have H := limit_of_sub_tendstoInMeasure hF (fun n ↦ (hFm n).prodMk (hZ.forall_aemeasurable n)) herror
  apply exact_payload_limit F Z G hG H a b ha hb _ hu
  have he' (n : ℕ) : {w | ¬IsMaxOn (F n w:T→ℝ) univ (a n w)}=∅ := by
    ext w; simp [F,RateupApproxArgmax.clip_max]
  simp_rw [he',measure_empty]
  exact tendsto_const_nhds

end Compact
#print axioms vector_limit_of_windows
#print axioms approx_payload_limit
end Asymptotics.HalfWindowPayload
end
