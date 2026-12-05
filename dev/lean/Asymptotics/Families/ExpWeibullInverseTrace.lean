module
public import Asymptotics.Families.ExpWeibullInverseGap
public import Asymptotics.Families.WeibullClanTraceMargin
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.ExpWeibull
open WeibullClan
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

@[expose] noncomputable def inverseTraceE (n : ℕ) (y : Fin n → ℝ) : EReal :=
  ⨆ q : inverseDomain, (((∑ i,inverseLog (y i) q.val)/n : ℝ) : EReal)

@[expose] noncomputable def inverseTrace (n : ℕ) (y : Fin n → ℝ) : ℝ :=
  (inverseTraceE n y).toReal

theorem inverseTrace_measurable (n : ℕ) : Measurable (inverseTrace n) := by
  apply measurable_ereal_toReal.comp
  exact measurable_logEnvelope (X:=Fin n → ℝ) (Θ:=ℝ × ℝ) inverseDomain (fun y q ↦ (∑ i,inverseLog (y i) q)/n)
    (fun q _ ↦ (Finset.measurable_fun_sum _ fun i _ ↦
      (inverseLog_continuous q).measurable.comp (measurable_pi_apply i)).div_const _)
    (fun y ↦ (continuousOn_finsetSum _ fun i _ ↦ inverseLog_continuousOn (y i)).div_const _)

theorem inverseTraceE_ne_bot (n : ℕ) (y : Fin n → ℝ) : inverseTraceE n y ≠ ⊥ := by
  let q : inverseDomain := ⟨(1,0),by exact (one_pos : (0:ℝ)<1)⟩
  have H : (((∑ i,inverseLog (y i) q.val)/n : ℝ) : EReal) ≤ inverseTraceE n y :=
    le_iSup (fun r : inverseDomain ↦ (((∑ i,inverseLog (y i) r.val)/n : ℝ) : EReal)) q
  exact ne_of_gt ((EReal.bot_lt_coe _).trans_le H)

theorem inverseTrace_bad_tendsto {p : Param} (hp : p∈chartDomain)
    (s : IIDSample P (logChartLaw p)) :
    ∃ m>0, Tendsto (fun n ↦ (Measure.pi fun _ : Fin n ↦ logChartLaw p).real
      {y | (∫ x,logChartDensity x p ∂logChartLaw p)-m < inverseTrace n y}) atTop (𝓝 0) := by
  obtain ⟨δ,hδ,G,hG,hgap⟩ := inverse_full_excludes hp s
  let T := ∫ x,logChartDensity x p ∂logChartLaw p
  let H (n : ℕ) : Set Ω := {w | empiricalMean s (fun y ↦ logChartDensity y p) n w<T+δ/2}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have M : AEMeasurable (empiricalMean s (fun y ↦ logChartDensity y p) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (logChartDensity_continuous p).measurable.comp_aemeasurable (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
      exact nullMeasurableSet_lt M aemeasurable_const
    · filter_upwards [s.empiricalMean_tendsto_ae (logChartDensity_continuous p).measurable
        (expweibull_truth_log_integrable hp)] with w hw
      exact hw.eventually (Iio_mem_nhds (show T<T+δ/2 by linarith))
  refine ⟨δ/2,half_pos hδ,?_⟩
  letI : IsProbabilityMeasure (logChartLaw p) := logChartLaw_probability hp.1 hp.2
  have hbound (n : ℕ) : (Measure.pi fun _ : Fin n ↦ logChartLaw p)
      {y | T-δ/2 < inverseTrace n y}≤P (G n)ᶜ+P (H n)ᶜ := by
    have h := s.tupleLaw (index:=fun i : Fin n ↦ (i:ℕ)) Fin.val_injective
    rw [← h.map_eq,Measure.map_apply_of_aemeasurable h.aemeasurable
      (measurableSet_lt measurable_const (inverseTrace_measurable n))]
    apply le_trans (measure_mono (t:=(G n)ᶜ∪(H n)ᶜ) ?_) (measure_union_le _ _)
    intro w hw
    by_contra! hn
    have hg : w∈G n := by by_contra h; exact hn (Or.inl h)
    have hh : w∈H n := by by_contra h; exact hn (Or.inr h)
    have hb : inverseTraceE n (fun i ↦ s.obs i w)≤((T-δ/2 : ℝ) : EReal) := by
      apply iSup_le
      intro q
      apply EReal.coe_le_coe_iff.mpr
      have hq := hgap n w hg q.val q.prop
      unfold inverseGap at hq
      have he : empiricalMean s (fun y ↦ inverseLog y q.val) n w=
          (∑ i : Fin n,inverseLog (s.obs i w) q.val)/n := by
        unfold empiricalMean
        rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul]
        ring
      rw [he] at hq
      change empiricalMean s (fun y ↦ logChartDensity y p) n w<T+δ/2 at hh
      linarith
    have hb' := EReal.toReal_le_toReal hb (inverseTraceE_ne_bot _ _) (EReal.coe_ne_top _)
    change T-δ/2 < inverseTrace n (fun i ↦ s.obs i w) at hw
    exact (not_lt_of_ge hb') hw
  apply (ENNReal.tendsto_toReal_zero_iff (fun n ↦ measure_ne_top _ _)).mpr
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using hG.add hH)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall hbound)
theorem inverseLog_physical {q : ℝ × ℝ} (hq : q∈UnivariateML.Weibull.domain) (y : ℝ) :
    inverseLog y (q.1,log q.2)=
      UnivariateML.Weibull.Inverse.logDensity q.1 q.2 (exp y)+y := by
  have ha : 0<q.2 := hq.2
  unfold inverseLog UnivariateML.Weibull.Inverse.logDensity
  rw [Real.rpow_def_of_pos (div_pos (exp_pos _) ha),log_div (exp_ne_zero _) ha.ne',log_exp]
  rw [show (y-log q.2)*(-q.1)=q.1*(log q.2-y) by ring]
  ring

theorem inverseTrace_at_max {n : ℕ} (y : Fin n → ℝ) {p : ℝ × ℝ}
    (hp : p∈UnivariateML.Weibull.domain)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ UnivariateML.Weibull.Inverse.logLik
      (fun i ↦ exp (y i)) q.1 q.2) UnivariateML.Weibull.domain p) :
    inverseTrace n y=(UnivariateML.Weibull.Inverse.logLik (fun i ↦ exp (y i)) p.1 p.2+∑ i,y i)/n := by
  let v := (UnivariateML.Weibull.Inverse.logLik (fun i ↦ exp (y i)) p.1 p.2+∑ i,y i)/n
  have H (q : ℝ × ℝ) (hq : q∈UnivariateML.Weibull.domain) :
      (∑ i,inverseLog (y i) (q.1,log q.2))/n =
        (UnivariateML.Weibull.Inverse.logLik (fun i ↦ exp (y i)) q.1 q.2+∑ i,y i)/n := by
    simp_rw [inverseLog_physical hq,Finset.sum_add_distrib]
    rfl
  have hE : inverseTraceE n y=(v : EReal) := by
    apply le_antisymm
    · apply iSup_le
      intro q
      apply EReal.coe_le_coe_iff.mpr
      let r := (q.val.1,exp q.val.2)
      have hr : r∈UnivariateML.Weibull.domain := ⟨q.prop,exp_pos _⟩
      have he := H r hr
      simp [r,log_exp] at he
      rw [he]
      apply div_le_div_of_nonneg_right _ (by positivity)
      exact add_le_add_left (hm hr) _
    · let q : inverseDomain := ⟨(p.1,log p.2),hp.1⟩
      have h := le_iSup (fun r : inverseDomain ↦ (((∑ i,inverseLog (y i) r.val)/n : ℝ) : EReal)) q
      change _ ≤ inverseTraceE n y at h
      change (((∑ i,inverseLog (y i) (p.1,log p.2))/n : ℝ) : EReal) ≤ _ at h
      rw [H p hp] at h
      exact h
  rw [inverseTrace,hE,EReal.toReal_coe]

theorem expweibull_small_shape_trace (n : ℕ) (hn : 2≤n) (y : Fin n → ℝ)
    (hy : Function.Injective y) (ε : ℝ) (hε : 0<ε) :
    ∃ B>0, ∀ q∈chartDomain, q.1<B →
      (∑ i,logChartDensity (y i) q)/n ≤ inverseTrace n y+ε := by
  have hn' : 0<n := by omega
  have hnR : (0:ℝ)<n := by exact_mod_cast hn'
  let x : Fin n → ℝ := fun i ↦ exp (y i)
  have hx (i : Fin n) : 0<x i := exp_pos _
  have hne : ∃ i j,x i≠x j := by
    refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
    intro h
    exact (by decide : (0:ℕ)≠1) (congrArg Fin.val (hy (exp_injective h)))
  obtain ⟨j,hj⟩ := maxObs_attained hn' y
  have htop : ∃ i,log (x i)=maxObs y := ⟨j,by simpa [x] using hj⟩
  obtain ⟨p,hp,hm,hlim,_⟩ := UnivariateML.EVExpWeibull.profile_face_limits hn' hx hne
    (M:=maxObs y) (fun i ↦ by simpa [x] using le_maxObs y i) htop
  have hv := inverseTrace_at_max y hp hm
  have hlt : UnivariateML.Weibull.Inverse.logLik x p.1 p.2<
      n*(inverseTrace n y+ε)-∑ i,y i := by
    rw [hv]
    field_simp [hnR.ne']
    nlinarith
  have hh := hlim.eventually (Iio_mem_nhds hlt)
  have hU := eventually_nhdsWithin_iff.mp hh
  obtain ⟨B,hB,hBU⟩ := Metric.mem_nhds_iff.mp hU
  refine ⟨B,hB,?_⟩
  intro q hq hqB
  have hqU := hBU (a:=q.1) (by rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos hq.1]; exact hqB)
  have hqI : q.1∈Ioi (0:ℝ) := hq.1
  have H := hqU hqI
  have hprofile : UnivariateML.ShapeFacesExpWeibull.logLik x q.1 (exp q.2.1) q.2.2
      ≤ UnivariateML.EVExpWeibull.shapeProfile x q.1 := by
    obtain ⟨r,hr,hm⟩ := UnivariateML.ShapeFacesExpWeibull.held_shape_attains hn' hx hq.1 hne
    apply le_csSup
    · refine ⟨UnivariateML.ShapeFacesExpWeibull.logLik x q.1 r.1 r.2,?_⟩
      rintro v ⟨w,hw,rfl⟩
      exact hm hw
    · exact ⟨(exp q.2.1,q.2.2),⟨exp_pos _,hq.2⟩,rfl⟩
  rw [expweibull_log_sum hq]
  apply (div_le_iff₀ hnR).mpr
  change UnivariateML.EVExpWeibull.shapeProfile x q.1<_ at H
  change UnivariateML.ShapeFacesExpWeibull.logLik x q.1 (exp q.2.1) q.2.2+_≤_
  linarith

end Asymptotics.ExpWeibull
end
