module

public import Asymptotics.Families.RateupWindowArgmax
public import Asymptotics.Families.RateupMarkedArgmax
import Mathlib.Topology.ContinuousMap.Ordered
import Mathlib.Topology.ContinuousMap.SecondCountableSpace
import Mathlib.MeasureTheory.Measure.FiniteMeasureProd

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupApproxArgmax

variable {T : Type*} [MetricSpace T] [CompactSpace T] [SecondCountableTopology T]
  [MeasurableSpace T] [BorelSpace T]
variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]

/-- Clip a criterion at its near-maximizer's attained value. It becomes
an exact maximizer, and the sup norm perturbation is the optimality gap. -/
noncomputable def clip (f : C(T,ℝ)) (a : T) : C(T,ℝ) :=
  ⟨fun t ↦ min (f t) (f a),f.continuous.min continuous_const⟩

theorem clip_continuous : Continuous (fun z : C(T,ℝ)×T ↦ clip z.1 z.2) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : (C(T,ℝ)×T)×T ↦ min (z.1.1 z.2) (z.1.1 z.1.2))
  exact (continuous_eval.comp (continuous_fst.fst.prodMk continuous_snd)).min
    (continuous_eval.comp continuous_fst)

theorem clip_max (f : C(T,ℝ)) (a : T) : IsMaxOn (clip f a : T→ℝ) univ a := by
  intro t _
  change min (f t) (f a)≤min (f a) (f a)
  simp

theorem clip_error (f : C(T,ℝ)) (a : T) {ε : ℝ} (hε : 0≤ε)
    (h : ∀ t : T,f t≤f a+ε) : ‖clip f a-f‖≤ε := by
  rw [ContinuousMap.norm_le _ hε]
  intro t
  change |min (f t) (f a)-f t|≤ε
  rcases le_total (f t) (f a) with hle|hle
  · simp [min_eq_left hle,hε]
  · rw [min_eq_right hle,abs_of_nonpos (sub_nonpos.mpr hle)]
    linarith [h t]

theorem compact_approx_argmax_limit (F : ℕ→Ω→C(T,ℝ)) (G : Ω'→C(T,ℝ))
    (a : ℕ→Ω→T) (b : Ω'→T) (ha : ∀ n,AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hF : TendstoInDistribution F atTop G (fun _ ↦ P) Q)
    (hmax : ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : T,F n w (a n w)+ε<F n w t}) atTop (𝓝 0))
    (hu : ∀ᵐ w ∂Q,∀ t : T,IsMaxOn (G w : T→ℝ) univ t→t=b w) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q := by
  let F' (n : ℕ) (w : Ω) := clip (F n w) (a n w)
  have hFm (n : ℕ) : AEMeasurable (F' n) P :=
    clip_continuous.measurable.comp_aemeasurable ((hF.forall_aemeasurable n).prodMk (ha n))
  have he : TendstoInMeasure P (fun n w ↦ F' n w-F n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax (ε/2) (half_pos hε))
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    by_contra! hbad
    have H := clip_error (F n w) (a n w) (half_pos hε).le (fun t ↦ le_of_not_gt (fun h ↦ hbad ⟨t,h⟩))
    change ε≤‖F' n w-F n w-0‖ at hw
    rw [sub_zero] at hw
    exact (not_le_of_gt (half_lt_self hε)) (hw.trans H)
  have H := limit_of_sub_tendstoInMeasure hF hFm he
  apply RateupArgmax.compact_argmax_limit F' G a b ha hb H _ hu
  have he' (n : ℕ) : {w | ¬IsMaxOn (F' n w:T→ℝ) univ (a n w)}=∅ := by
    ext w; simp [F',clip_max]
  simp_rw [he',measure_empty]
  exact tendsto_const_nhds

theorem marked_compact_approx_argmax_limit (F : ℕ→Ω→C(T,ℝ)) (S : ℕ→Ω→ℝ)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure ℝ)
    (hF : TendstoInDistribution (fun n w ↦ (F n w,S n w)) atTop id (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)))
    (a : ℕ→Ω→T) (b : C(T,ℝ)→T)
    (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hmax : ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : T,F n w (a n w)+ε<F n w t}) atTop (𝓝 0))
    (hu : ∀ᵐ (f : C(T,ℝ)) ∂(Q : Measure C(T,ℝ)),∀ t : T,IsMaxOn (f:T→ℝ) univ t→t=b f) :
    TendstoInDistribution (fun n w ↦ (a n w,S n w)) atTop
      (fun z : C(T,ℝ)×ℝ ↦ (b z.1,z.2)) (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) := by
  let F' (n : ℕ) (w : Ω) := clip (F n w) (a n w)
  have hFm (n : ℕ) : AEMeasurable (F' n) P :=
    clip_continuous.measurable.comp_aemeasurable
      ((measurable_fst.comp_aemeasurable (hF.forall_aemeasurable n)).prodMk (ha n))
  have he : TendstoInMeasure P (fun n w ↦ (F' n w,S n w)-(F n w,S n w)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax (ε/2) (half_pos hε))
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    by_contra hbad
    have H := clip_error (F n w) (a n w) (half_pos hε).le (fun t ↦ le_of_not_gt (fun h ↦ hbad ⟨t,h⟩))
    change ε≤‖(F' n w,S n w)-(F n w,S n w)-0‖ at hw
    simp [Prod.norm_def] at hw
    exact (not_le_of_gt (half_lt_self hε)) (hw.trans H)
  have H := limit_of_sub_tendstoInMeasure hF (fun n ↦ (hFm n).prodMk
    (measurable_snd.comp_aemeasurable (hF.forall_aemeasurable n))) he
  apply RateupMarkedArgmax.marked_compact_argmax_limit F' S Q N H a b ha hb _ hu
  have he' (n : ℕ) : {w | ¬IsMaxOn (F' n w:T→ℝ) univ (a n w)}=∅ := by
    ext w; simp [F',clip_max]
  simp_rw [he',measure_empty]
  exact tendsto_const_nhds

local notation "K" => Metric.closedBall (0:ℝ) 1

theorem window_approx_argmax_limit (X : ℕ→Ω→ℝ) (hm : ∀ n, AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (G : ℝ→ℕ→Ω→C(K,ℝ)) (Q : ℝ→ProbabilityMeasure C(K,ℝ))
    (hG : ∀ R>0, TendstoInDistribution (G R) atTop id (fun _ ↦ P) (Q R : Measure C(K,ℝ)))
    (huniq : ∀ R>0, ∀ᵐ (f : C(K,ℝ)) ∂(Q R : Measure C(K,ℝ)),
      ∀ s t : K, IsMaxOn (f : K→ℝ) univ s → IsMaxOn (f : K→ℝ) univ t → s=t)
    (hmax : ∀ R>0, ∀ ε>0, Tendsto (fun n ↦ P {w | ∃ t s : K, R*(t:ℝ)=X n w ∧
      G R n w t+ε<G R n w s}) atTop (𝓝 0)) :
    ∃ (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ), IsMaxOn (f : K→ℝ) univ (a f)) ∧
      TendstoInDistribution X atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (Q R).map (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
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
      exact (((hm n).div_const R).aestronglyMeasurable.restrict.piecewise hA' (measurable_subtype_coe.comp_aemeasurable (ha.comp_aemeasurable ((hG R hR).forall_aemeasurable n))).aestronglyMeasurable.restrict).aemeasurable
    exact hM.subtype_mk
  have hU (R : ℝ) (hR : 0<R) : TendstoInDistribution (u R) atTop a (fun _ ↦ P) (Q R : Measure C(K,ℝ)) := by
    apply compact_approx_argmax_limit (G R) id (u R) a (hu R hR) ha.aemeasurable (hG R hR) ?_ ?_
    · intro ε hε
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax R hR ε hε)
        (Eventually.of_forall fun _ ↦ bot_le)
      apply Eventually.of_forall
      intro n
      apply measure_mono
      rintro w ⟨t,ht⟩
      by_cases hh : |X n w|≤R
      · refine ⟨u R n w,t,?_,ht⟩
        simp [u,hh,hR]
        field_simp
      · exfalso
        have hle := hA (G R n w) (mem_univ t)
        change G R n w t≤G R n w (a (G R n w)) at hle
        have he : u R n w=a (G R n w) := by simp [u,hh,hR]
        rw [he] at ht
        linarith
    · filter_upwards [huniq R hR] with f hf t ht
      exact hf t (a f) ht (hA f)
  let Y (R : ℝ) (n : ℕ) (w : Ω) := R*(u R n w:ℝ)
  let H (R : ℝ) := (Q R).map (fun f ↦ R*(a f:ℝ))
  have hY (R : ℝ) (hR : 0<R) : TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (H R : Measure ℝ) := by
    have h := (hU R hR).continuous_comp (g:=fun t : K ↦ R*(t:ℝ)) (continuous_subtype_val.const_mul R)
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(H R : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ)=H R := by apply Subtype.ext; simp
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
  exact ⟨a,L,ha,hA,hL,hH⟩

theorem marked_window_approx_argmax_limit (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (S : ℕ→Ω→ℝ) (hs : ∀ n,AEMeasurable (S n) P)
    (N : ProbabilityMeasure ℝ)
    (G : ℝ→ℕ→Ω→C(K,ℝ)) (Q : ℝ→ProbabilityMeasure C(K,ℝ))
    (hG : ∀ R>0,TendstoInDistribution (fun n w ↦ (G R n w,S n w)) atTop id (fun _ ↦ P)
      ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)))
    (huniq : ∀ R>0,∀ᵐ (f : C(K,ℝ)) ∂(Q R : Measure C(K,ℝ)),
      ∀ s t : K,IsMaxOn (f:K→ℝ) univ s → IsMaxOn (f:K→ℝ) univ t → s=t)
    (hmax : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t s : K,R*(t:ℝ)=X n w ∧
      G R n w t+ε<G R n w s}) atTop (𝓝 0)) :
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

  have hMax (R : ℝ) (hR : 0<R) (ε : ℝ) (hε : 0<ε) :
      Tendsto (fun n ↦ P {w | ∃ t : K,G R n w (u R n w)+ε<G R n w t}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax R hR ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    rintro w ⟨t,ht⟩
    by_cases hh : |X n w|≤R
    · refine ⟨u R n w,t,?_,ht⟩
      simp [u,hh,hR]
      field_simp
    · exfalso
      have hle := hA (G R n w) (mem_univ t)
      change G R n w t≤G R n w (a (G R n w)) at hle
      have he : u R n w=a (G R n w) := by simp [u,hh,hR]
      rw [he] at ht
      linarith

  have hU (R : ℝ) (hR : 0<R) : TendstoInDistribution (fun n w ↦ (u R n w,S n w)) atTop
      (fun z : C(K,ℝ)×ℝ ↦ (a z.1,z.2)) (fun _ ↦ P)
      ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)) := by
    apply marked_compact_approx_argmax_limit (G R) S (Q R) N (hG R hR) _ a (hu R hR) ha (hMax R hR)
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
  have hf := RateupMarkedArgmax.window_transfer (fun n w ↦ (X n w,S n w)) (fun n ↦ (hm n).prodMk (hs n))
    (fun R n w ↦ (Y R n w,S n w)) V (L.prod N) hY' hV
    (fun ε hε ↦ (happ ε hε).mono fun R hR ↦ hR.mono fun n hn ↦ by simpa using hn)
  exact ⟨a,L,ha,hA,hf,hH⟩

end Asymptotics.RateupApproxArgmax
end
