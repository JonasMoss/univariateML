module

public import Asymptotics.Families.RateupArgmax
public import Asymptotics.Basic.Argmax
public import Mathlib.MeasureTheory.Measure.Prokhorov
public import Mathlib.MeasureTheory.Measure.TightNormed
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal
namespace Asymptotics.RateupWindowArgmax

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- An eventually tight sequence approximable by converging window
statistics has a weak limit. The window laws converge to that same law.
The approximation here is equality outside a set of arbitrarily small
probability (as when an estimator lies within the window). -/
theorem limit_of_windows (X : ℕ→Ω→ℝ) (hm : ∀ n, AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (Y : ℝ→ℕ→Ω→ℝ) (Q : ℝ→ProbabilityMeasure ℝ)
    (hY : ∀ R>0, TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure ℝ))
    (happrox : ∀ ε>0, ∀ᶠ R : ℝ in atTop, ∀ᶠ n : ℕ in atTop,
      P {w | X n w≠Y R n w}≤ENNReal.ofReal ε) :
    ∃ L : ProbabilityMeasure ℝ, TendstoInDistribution X atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto Q atTop (𝓝 L) := by
  let μ (n : ℕ) : ProbabilityMeasure ℝ := ⟨P.map (X n),inferInstance⟩
  have hT : IsTightMeasureSet (range (fun n ↦ (μ n : Measure ℝ))) := by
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
  have htest (f : BoundedContinuousFunction ℝ ℝ) (ε : ℝ) (hε : 0<ε) :
      ∀ᶠ R : ℝ in atTop, ∀ᶠ n : ℕ in atTop,
        |(∫ x,f x ∂(μ n : Measure ℝ))-(∫ x,f x ∂(Q R : Measure ℝ))|≤ε := by
    let δ := ε/(4*(‖f‖+1))
    have hδ : 0<δ := by dsimp [δ]; positivity
    filter_upwards [happrox δ hδ,eventually_gt_atTop (0:ℝ)] with R hR hR'
    have hlim := (ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp (hY R hR').tendsto) f
    have hlim' : Tendsto (fun n ↦ ∫ w,f (Y R n w) ∂P) atTop (𝓝 (∫ x,f x ∂(Q R : Measure ℝ))) := by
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
    change |(∫ x,f x ∂(P.map (X n)))-(∫ x,f x ∂(Q R : Measure ℝ))|≤ε
    rw [integral_map (hm n) f.continuous.aestronglyMeasurable]
    rw [Real.dist_eq] at hn'
    exact (abs_sub_le _ _ _).trans (by linarith)
  have htest_limit (L' : ProbabilityMeasure ℝ) (hL' : MapClusterPt L' atTop μ)
      (f : BoundedContinuousFunction ℝ ℝ) : Tendsto (fun R ↦ ∫ x,f x ∂(Q R : Measure ℝ)) atTop
        (𝓝 (∫ x,f x ∂(L' : Measure ℝ))) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [htest f (ε/2) (half_pos hε)] with R hR
    have hclosed : IsClosed {m : ProbabilityMeasure ℝ |
        |(∫ x,f x ∂(m : Measure ℝ))-(∫ x,f x ∂(Q R : Measure ℝ))|≤ε/2} := by
      exact isClosed_le ((ProbabilityMeasure.continuous_integral_boundedContinuousFunction f).sub continuous_const).abs continuous_const
    have hmem' : L'∈{m : ProbabilityMeasure ℝ |
        |(∫ x,f x ∂(m : Measure ℝ))-(∫ x,f x ∂(Q R : Measure ℝ))|≤ε/2} :=
      hclosed.mem_of_mapClusterPt hL' hR
    rw [Real.dist_eq,abs_sub_comm]
    exact (show |(∫ x,f x ∂(L' : Measure ℝ))-(∫ x,f x ∂(Q R : Measure ℝ))|≤ε/2 from hmem').trans_lt (half_lt_self hε)
  have hQL : Tendsto Q atTop (𝓝 L) :=
    ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr (htest_limit L hL)
  refine ⟨L,⟨hm,aemeasurable_id,?_⟩,hQL⟩
  have hμ : Tendsto μ atTop (𝓝 L) := hK.tendsto_nhds_of_unique_mapClusterPt hmem (fun L' _ hL' ↦
    tendsto_nhds_unique (ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr (htest_limit L' hL')) hQL)
  have he : (⟨(L : Measure ℝ).map id,inferInstance⟩ : ProbabilityMeasure ℝ)=L := by apply Subtype.ext; simp
  rw [he]
  exact hμ

local notation "K" => Metric.closedBall (0:ℝ) 1

/-- A measurable selector for the smallest compact-window maximizer. -/
theorem compact_selector_exists :
    ∃ a : C(K,ℝ)→K, Measurable a ∧ ∀ f : C(K,ℝ), IsMaxOn (f : K→ℝ) univ (a f) := by
  let clamp (x : ℝ) : K := ⟨max (-1) (min 1 x),by
    rw [mem_closedBall,Real.dist_eq,sub_zero]
    exact abs_le.mpr ⟨le_max_left _ _,max_le (by norm_num) (min_le_left _ _)⟩⟩
  have hc : Continuous clamp := (continuous_const.max (continuous_const.min continuous_id)).subtype_mk _
  obtain ⟨a,ha,hmax⟩ := exists_measurable_argmax_on_compact (D:=C(K,ℝ))
    (F:=fun f x ↦ f (clamp x)) (isCompact_closedBall (0:ℝ) 1)
    ⟨0,mem_closedBall_self zero_le_one⟩
    (continuous_eval.comp (continuous_fst.prodMk (hc.comp continuous_snd)))
  have hclamp (t : K) : clamp t=t := by
    apply Subtype.ext
    have ht : dist (t:ℝ) 0≤1 := t.property
    rw [Real.dist_eq,sub_zero,abs_le] at ht
    exact max_eq_right (ht.1.trans_eq (min_eq_right ht.2).symm) |>.trans (min_eq_right ht.2)
  let b (f : C(K,ℝ)) : K := ⟨a f,(hmax f).1⟩
  refine ⟨b,ha.subtype_mk,?_⟩
  intro f t _
  have h := (hmax f).2 t.property
  change f (clamp t)≤f (clamp (a f)) at h
  rw [hclamp t,show clamp (a f)=b f from hclamp (b f)] at h
  exact h

/-- The law of the global maximizer is the limit of compact-window
argmax laws, provided the global estimator is tight and the window
limit has a unique maximizer. This avoids assuming the global path
law in the argmax continuous-mapping step. -/
theorem window_argmax_limit (X : ℕ→Ω→ℝ) (hm : ∀ n, AEMeasurable (X n) P)
    (ht : BoundedInProbability P X)
    (G : ℝ→ℕ→Ω→C(K,ℝ)) (Q : ℝ→ProbabilityMeasure C(K,ℝ))
    (hG : ∀ R>0, TendstoInDistribution (G R) atTop id (fun _ ↦ P) (Q R : Measure C(K,ℝ)))
    (huniq : ∀ R>0, ∀ᵐ (f : C(K,ℝ)) ∂(Q R : Measure C(K,ℝ)),
      ∀ s t : K, IsMaxOn (f : K→ℝ) univ s → IsMaxOn (f : K→ℝ) univ t → s=t)
    (hmax : ∀ R>0, Tendsto (fun n ↦ P {w | ∃ t : K, R*(t:ℝ)=X n w ∧
      ¬IsMaxOn (G R n w : K→ℝ) univ t}) atTop (𝓝 0)) :
    ∃ (a : C(K,ℝ)→K) (L : ProbabilityMeasure ℝ),
      Measurable a ∧ (∀ f : C(K,ℝ), IsMaxOn (f : K→ℝ) univ (a f)) ∧
      TendstoInDistribution X atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun R ↦ (Q R).map (fun f ↦ R*(a f:ℝ))) atTop (𝓝 L) := by
  classical
  obtain ⟨a,ha,hA⟩ := compact_selector_exists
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
    apply RateupArgmax.compact_argmax_limit (G R) id (u R) a (hu R hR) ha.aemeasurable (hG R hR) ?_ ?_
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hmax R hR)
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
  obtain ⟨L,hL,hH⟩ := limit_of_windows X hm ht Y H hY happ
  exact ⟨a,L,ha,hA,hL,hH⟩

end Asymptotics.RateupWindowArgmax
end
