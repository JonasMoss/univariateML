module

public import Asymptotics.Families.RateupWindowArgmax
public import Asymptotics.Families.RateupJointFunctional
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupMarkedArgmax

variable {T : Type*} [MetricSpace T] [CompactSpace T] [MeasurableSpace T] [BorelSpace T]
  [MeasurableSpace C(T,ℝ)] [BorelSpace C(T,ℝ)]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Compact argmax mapping with an additional real mark. No finite
sample uniqueness or continuity of the selector is assumed. -/
theorem marked_compact_argmax_limit (G : ℕ→Ω→C(T,ℝ)) (S : ℕ→Ω→ℝ)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure ℝ)
    (hG : TendstoInDistribution (fun n w ↦ (G n w,S n w)) atTop id (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)))
    (a : ℕ→Ω→T) (b : C(T,ℝ)→T)
    (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hm : Tendsto (fun n ↦ P {w | ¬IsMaxOn (G n w : T→ℝ) univ (a n w)}) atTop (𝓝 0))
    (hu : ∀ᵐ (f : C(T,ℝ)) ∂(Q : Measure C(T,ℝ)),∀ t : T,IsMaxOn (f:T→ℝ) univ t → t=b f) :
    TendstoInDistribution (fun n w ↦ (a n w,S n w)) atTop
      (fun z : C(T,ℝ)×ℝ ↦ (b z.1,z.2)) (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) := by
  let V := (Q : Measure C(T,ℝ)).prod (N : Measure ℝ)
  have hs (n : ℕ) : AEMeasurable (S n) P := measurable_snd.comp_aemeasurable (hG.forall_aemeasurable n)
  have hb' : Measurable (fun z : C(T,ℝ)×ℝ ↦ (b z.1,z.2)) := (hb.comp measurable_fst).prodMk measurable_snd
  refine ⟨fun n ↦ (ha n).prodMk (hs n),hb'.aemeasurable,?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro C hC
  let A : Set (C(T,ℝ)×ℝ) := {z | ∃ t : T,(t,z.2)∈C ∧ IsMaxOn (z.1:T→ℝ) univ t}
  let B : Set ((C(T,ℝ)×ℝ)×T) := {z | (z.2,z.1.2)∈C ∧ IsMaxOn (z.1.1:T→ℝ) univ z.2}
  have hB : IsClosed B := by
    have he : B = (fun z : (C(T,ℝ)×ℝ)×T ↦ (z.2,z.1.2)) ⁻¹' C ∩
        ⋂ t : T,{z : (C(T,ℝ)×ℝ)×T | z.1.1 t≤z.1.1 z.2} := by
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
  have hlim : V A≤V.map (fun z : C(T,ℝ)×ℝ ↦ (b z.1,z.2)) C := by
    rw [Measure.map_apply hb' hC.measurableSet]
    apply measure_mono_ae
    have hu' : ∀ᵐ z ∂V, ∀ t : T,IsMaxOn (z.1:T→ℝ) univ t → t=b z.1 := by
      exact ae_of_ae_map (f:=Prod.fst) (μ:=V) (p:=fun f : C(T,ℝ) ↦ ∀ t : T, IsMaxOn (f:T→ℝ) univ t → t=b f) measurable_fst.aemeasurable (by simpa [V] using hu)
    filter_upwards [hu'] with z hz
    rintro ⟨t,ht,hmax⟩
    change (b z.1,z.2)∈C
    rwa [← hz t hmax]
  have hineq (n : ℕ) : (P.map (fun w ↦ (a n w,S n w))) C≤
      (P.map (fun w ↦ (G n w,S n w))) A+P {w | ¬IsMaxOn (G n w:T→ℝ) univ (a n w)} := by
    rw [Measure.map_apply_of_aemeasurable ((ha n).prodMk (hs n)) hC.measurableSet,
      Measure.map_apply_of_aemeasurable (hG.forall_aemeasurable n) hA.measurableSet]
    refine (measure_mono (t:=(fun w ↦ (G n w,S n w)) ⁻¹' A ∪ {w | ¬IsMaxOn (G n w:T→ℝ) univ (a n w)}) ?_).trans (measure_union_le _ _)
    intro w hw
    by_cases h : IsMaxOn (G n w:T→ℝ) univ (a n w)
    · exact Or.inl ⟨a n w,hw,h⟩
    · exact Or.inr h
  have H := limsup_le_limsup (f:=atTop) (Eventually.of_forall hineq)
  change _ ≤ limsup ((fun n ↦ (P.map (fun w ↦ (G n w,S n w))) A)+(fun n ↦ P {w | ¬IsMaxOn (G n w:T→ℝ) univ (a n w)})) atTop at H
  rw [ENNReal.limsup_add_of_right_tendsto_zero hm] at H
  have h := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hG.tendsto hA
  simp only [ProbabilityMeasure.coe_mk,Measure.map_id] at h
  exact H.trans (h.trans hlim)

/-- Approximation by increasingly large windows, with a known limit
of the window laws. Only equality with high probability is required. -/
theorem window_transfer {E : Type*} [MetricSpace E] [SecondCountableTopology E]
    [MeasurableSpace E] [BorelSpace E]
    (X : ℕ→Ω→E) (hm : ∀ n,AEMeasurable (X n) P)
    (Y : ℝ→ℕ→Ω→E) (Q : ℝ→ProbabilityMeasure E) (L : ProbabilityMeasure E)
    (hY : ∀ R>0,TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure E))
    (hQL : Tendsto Q atTop (𝓝 L))
    (happrox : ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,P {w | X n w≠Y R n w}≤ENNReal.ofReal ε) :
    TendstoInDistribution X atTop id (fun _ ↦ P) (L : Measure E) := by
  let μ (n : ℕ) : ProbabilityMeasure E := ⟨P.map (X n),inferInstance⟩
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
  refine ⟨hm,aemeasurable_id,?_⟩
  have hL : (⟨(L : Measure E).map id,inferInstance⟩ : ProbabilityMeasure E)=L := by apply Subtype.ext; simp
  rw [hL]
  apply ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr
  intro f
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  have h := ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp hQL f
  obtain ⟨R,hR,hR'⟩ := ((htest f (ε/3) (by positivity)).and (Metric.tendsto_nhds.mp h (ε/3) (by positivity))).exists
  filter_upwards [hR] with n hn
  rw [Real.dist_eq] at hR' ⊢
  exact (abs_sub_le _ _ _).trans_lt (by linarith)

local notation "K" => Metric.closedBall (0:ℝ) 1

/-- The global fast argmax is asymptotically independent of the regular
score if this is true in every compact-window experiment. -/
theorem marked_window_argmax_limit (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (S : ℕ→Ω→ℝ) (hs : ∀ n,AEMeasurable (S n) P)
    (N : ProbabilityMeasure ℝ)
    (G : ℝ→ℕ→Ω→C(K,ℝ)) (Q : ℝ→ProbabilityMeasure C(K,ℝ))
    (hG : ∀ R>0,TendstoInDistribution (fun n w ↦ (G R n w,S n w)) atTop id (fun _ ↦ P)
      ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)))
    (huniq : ∀ R>0,∀ᵐ (f : C(K,ℝ)) ∂(Q R : Measure C(K,ℝ)),
      ∀ s t : K,IsMaxOn (f:K→ℝ) univ s → IsMaxOn (f:K→ℝ) univ t → s=t)
    (hmax : ∀ R>0,Tendsto (fun n ↦ P {w | ∃ t : K,R*(t:ℝ)=X n w ∧
      ¬IsMaxOn (G R n w:K→ℝ) univ t}) atTop (𝓝 0)) :
    ∃ (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ),IsMaxOn (f:K→ℝ) univ (a f)) ∧
      TendstoInDistribution (fun n w ↦ (X n w,S n w)) atTop id (fun _ ↦ P)
        ((L : Measure ℝ).prod (N : Measure ℝ)) ∧
      Tendsto (fun R ↦ (Q R).map (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
  have hP (R : ℝ) (hR : 0<R) : TendstoInDistribution (G R) atTop id (fun _ ↦ P) (Q R : Measure C(K,ℝ)) := by
    have h := (hG R hR).continuous_comp continuous_fst
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(Q R : Measure C(K,ℝ)).map id,inferInstance⟩ : ProbabilityMeasure C(K,ℝ)) =
        ⟨((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map (Prod.fst ∘ id),
          by let := measurable_fst.aemeasurable (μ:=(Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)); infer_instance⟩ := by
      apply Subtype.ext
      change (Q R : Measure C(K,ℝ)).map id = ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map Prod.fst
      simp
    rw [he]
    exact h.tendsto
  obtain ⟨a,ha,hA⟩ := RateupWindowArgmax.compact_selector_exists
  let u (R : ℝ) (n : ℕ) (w : Ω) : K :=
    if h : |X n w|≤R ∧ 0<R then
      ⟨X n w/R,by rw [mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos h.2]; exact (div_le_one h.2).mpr h.1⟩
    else a (G R n w)
  have hu (R : ℝ) (hR : 0<R) (n : ℕ) : AEMeasurable (u R n) P := by
    let A := {w | |X n w|≤R}
    have hA' : NullMeasurableSet A P := nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable (hm n)) aemeasurable_const
    have hM : AEMeasurable (fun w ↦ (u R n w:ℝ)) P := by
      have he : (fun w ↦ (u R n w:ℝ)) = A.piecewise (fun w ↦ X n w/R) (fun w ↦ (a (G R n w):ℝ)) := by
        ext w
        by_cases h : |X n w|≤R
        · simp [u,h,hR,A]
        · simp [u,h,hR,A]
      rw [he]
      exact (((hm n).div_const R).aestronglyMeasurable.restrict.piecewise hA' (measurable_subtype_coe.comp_aemeasurable (ha.comp_aemeasurable ((hP R hR).forall_aemeasurable n))).aestronglyMeasurable.restrict).aemeasurable
    exact hM.subtype_mk

  have hMax (R : ℝ) (hR : 0<R) : Tendsto (fun n ↦ P {w | ¬IsMaxOn (G R n w:K→ℝ) univ (u R n w)}) atTop (𝓝 0)  := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax R hR)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    by_cases hh : |X n w|≤R
    · refine ⟨u R n w,?_,hw⟩
      simp [u,hh,hR]
      field_simp
    · exfalso
      apply hw
      simpa [u,hh,hR] using hA (G R n w)

  have hU (R : ℝ) (hR : 0<R) : TendstoInDistribution (fun n w ↦ (u R n w,S n w)) atTop
      (fun z : C(K,ℝ)×ℝ ↦ (a z.1,z.2)) (fun _ ↦ P)
      ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)) := by
    apply marked_compact_argmax_limit (G R) S (Q R) N (hG R hR) _ a (hu R hR) ha (hMax R hR)
    filter_upwards [huniq R hR] with f hf t ht
    exact hf t (a f) ht (hA f)
  let Y (R : ℝ) (n : ℕ) (w : Ω) := R*(u R n w:ℝ)
  let H (R : ℝ) := (Q R).map (fun f ↦ R*(a f:ℝ))
  have hY (R : ℝ) (hR : 0<R) : TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (H R : Measure ℝ) := by
    have h := (hU R hR).continuous_comp (g:=fun z : K×ℝ ↦ R*(z.1:ℝ)) ((continuous_subtype_val.comp continuous_fst).const_mul R)
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(H R : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ)=
        ⟨((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map (fun z ↦ R*(a z.1:ℝ)),
          by let := h.aemeasurable_limit; infer_instance⟩ := by
      apply Subtype.ext
      change (H R : Measure ℝ).map id = ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map ((fun f ↦ R*(a f:ℝ)) ∘ Prod.fst)
      have hf : Measurable (fun f : C(K,ℝ) ↦ R*(a f:ℝ)) := (continuous_subtype_val.const_mul R).measurable.comp ha
      rw [← Measure.map_map hf measurable_fst,Measure.map_fst_prod]
      simp [H]
    rw [he]
    exact h.tendsto
  have happ (ε : ℝ) (hε : 0<ε) : ∀ᶠ R : ℝ in atTop, ∀ᶠ n : ℕ in atTop,
      P {w | X n w≠Y R n w}≤ENNReal.ofReal ε := by
    obtain ⟨r,hr,hrt⟩ := ht (ENNReal.ofReal ε) (by positivity)
    filter_upwards [eventually_ge_atTop r,eventually_gt_atTop (0:ℝ)] with R hR hR'
    filter_upwards [hrt] with n hn
    refine (measure_mono (t:={w | r<‖X n w‖}) ?_).trans hn.le
    intro w hw
    by_contra hh
    have hle : |X n w|≤R := (by simpa [Real.norm_eq_abs] using not_lt.mp hh : |X n w|≤r).trans hR
    apply hw
    simp [Y,u,hle,hR']
    field_simp

  obtain ⟨L,hL,hH⟩ := RateupWindowArgmax.limit_of_windows X hm ht Y H hY happ
  let V (R : ℝ) := (H R).prod N
  have hV : Tendsto V atTop (𝓝 (L.prod N)) :=
    ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp (hH.prodMk_nhds tendsto_const_nhds)
  have hY' (R : ℝ) (hR : 0<R) : TendstoInDistribution (fun n w ↦ (Y R n w,S n w)) atTop id (fun _ ↦ P)
      (V R : Measure (ℝ×ℝ)) := by
    have h := (hU R hR).continuous_comp (g:=fun z : K×ℝ ↦ (R*(z.1:ℝ),z.2))
      (((continuous_subtype_val.comp continuous_fst).const_mul R).prodMk continuous_snd)
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(V R : Measure (ℝ×ℝ)).map id,inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
        ⟨((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map (fun z ↦ (R*(a z.1:ℝ),z.2)),
          by let := h.aemeasurable_limit; infer_instance⟩ := by
      apply Subtype.ext
      change (V R : Measure (ℝ×ℝ)).map id = ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map (Prod.map (fun f ↦ R*(a f:ℝ)) id)
      have hf : Measurable (fun f : C(K,ℝ) ↦ R*(a f:ℝ)) := (continuous_subtype_val.const_mul R).measurable.comp ha
      rw [← Measure.map_prod_map _ _ hf measurable_id,Measure.map_id,Measure.map_id]
      rfl
    rw [he]
    exact h.tendsto
  have hf := window_transfer (fun n w ↦ (X n w,S n w)) (fun n ↦ (hm n).prodMk (hs n))
    (fun R n w ↦ (Y R n w,S n w)) V (L.prod N) hY' hV
    (fun ε hε ↦ (happ ε hε).mono fun R hR ↦ hR.mono fun n hn ↦ by simpa using hn)
  exact ⟨a,L,ha,hA,hf,hH⟩

end Asymptotics.RateupMarkedArgmax
end
