module

public import Asymptotics.Basic.WindowWinner
public import Asymptotics.Basic.Argmax
public import Mathlib.MeasureTheory.Measure.Prokhorov
public import Mathlib.MeasureTheory.Measure.TightNormed
public import Mathlib.MeasureTheory.Measure.FiniteMeasureProd
import Mathlib.Topology.ContinuousMap.Ordered

set_option linter.style.header false
set_option linter.unusedSectionVars false

/-! # Argmax continuous mapping with compact windows

One theorem, `marked_winner`, covers exact and approximate maximizers of
a random criterion on a compact index space, with a real mark carried
along. Clip the criterion at the reported index (`clip`) and apply the
closed projection bound `compact_winner_report` of
`Basic.WindowWinner`. Only the limiting
criterion needs a unique maximizer. Windows `R • [-1, 1]` of growing
radius then give the global law of a tight real estimator
(`marked_window_argmax`, `window_argmax`).

## Deviations

The global limit law is not assumed. Prokhorov's theorem produces it,
and it is identified as the limit of the window argmax laws. Windows are
rescalings of the closed unit ball of `ℝ`.
-/

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal NNReal

namespace Asymptotics.Argmax

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Replace the limit variable of a weak limit by one with the same law. -/
theorem law_congr {E Ω' Ω₀ : Type*} [TopologicalSpace E] [MeasurableSpace E]
    [OpensMeasurableSpace E] [MeasurableSpace Ω'] [MeasurableSpace Ω₀]
    {Q : Measure Ω'} [IsProbabilityMeasure Q] {Q₀ : Measure Ω₀} [IsProbabilityMeasure Q₀]
    {X : ℕ → Ω → E} {Z : Ω' → E} {Z₀ : Ω₀ → E}
    (h : TendstoInDistribution X atTop Z (fun _ ↦ P) Q) (hZ₀ : AEMeasurable Z₀ Q₀)
    (he : Q.map Z = Q₀.map Z₀) : TendstoInDistribution X atTop Z₀ (fun _ ↦ P) Q₀ := by
  refine ⟨h.forall_aemeasurable, hZ₀, ?_⟩
  convert h.tendsto using 3
  exact congrArg 𝓝 (Subtype.ext he.symm)

section Compact

variable {T : Type*} [MetricSpace T] [CompactSpace T]
  {Ω' : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]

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

variable [MeasurableSpace T] [BorelSpace T]

/-- Exact maximizers are near maximizers for every slack. -/
theorem near_of_exact {F : ℕ → Ω → C(T,ℝ)} {a : ℕ → Ω → T}
    (h : Tendsto (fun n ↦ P {w | ¬IsMaxOn (F n w : T → ℝ) univ (a n w)}) atTop (𝓝 0)) :
    ∀ ε > 0, Tendsto (fun n ↦ P {w | ∃ t : T, F n w (a n w) + ε < F n w t}) atTop (𝓝 0) :=
  fun ε hε ↦ tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ zero_le)
    fun _ ↦ measure_mono fun _ ⟨t, ht⟩ hm ↦ absurd (hm (mem_univ t)) (not_le.mpr (by linarith))

/-- **Argmax continuous mapping on a compact index space.** Near
maximizers of a random criterion converge jointly with a real mark when
the limiting criterion has an almost surely unique maximizer. Neither
finite-sample uniqueness nor a measurable selection is needed. -/
theorem marked_winner {M : Type*} [NormedAddCommGroup M] [SecondCountableTopology M]
    [MeasurableSpace M] [BorelSpace M]
    {S : ℕ → Ω → M} {F : ℕ → Ω → C(T,ℝ)} {Z : Ω' → M × C(T,ℝ)}
    (hX : TendstoInDistribution (fun n w ↦ (S n w, F n w)) atTop Z (fun _ ↦ P) Q)
    {a : ℕ → Ω → T} {b : Ω' → T} (ha : ∀ n, AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hmax : ∀ ε > 0, Tendsto (fun n ↦ P {w | ∃ t : T, F n w (a n w) + ε < F n w t}) atTop (𝓝 0))
    (hu : ∀ᵐ w ∂Q, ∀ t : T, IsMaxOn ((Z w).2 : T → ℝ) univ t → t = b w) :
    TendstoInDistribution (fun n w ↦ (a n w, S n w)) atTop (fun w ↦ (b w, (Z w).1))
      (fun _ ↦ P) Q := by
  let X (n : ℕ) (w : Ω) : M × C(T,ℝ) := (S n w, clip (F n w) (a n w))
  have hS (n : ℕ) : AEMeasurable (S n) P :=
    measurable_fst.comp_aemeasurable (hX.forall_aemeasurable n)
  have hXm (n : ℕ) : AEMeasurable (X n) P := (hS n).prodMk
    (clip_continuous.measurable.comp_aemeasurable
      ((measurable_snd.comp_aemeasurable (hX.forall_aemeasurable n)).prodMk (ha n)))
  have he : TendstoInMeasure P (fun n w ↦ X n w - (S n w, F n w)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (hmax (ε/2) (half_pos hε)) (fun _ ↦ zero_le) fun n ↦ measure_mono fun w hw ↦ ?_
    by_contra hbad
    have H := clip_error (F n w) (a n w) (half_pos hε).le
      (fun t ↦ le_of_not_gt fun h ↦ hbad ⟨t, h⟩)
    change ε ≤ ‖X n w - (S n w, F n w) - 0‖ at hw
    simp [X, Prod.norm_def] at hw
    exact (not_le_of_gt (half_lt_self hε)) (hw.trans H)
  refine compact_winner_report (R := fun z : M × T ↦ (z.2, z.1))
    (continuous_snd.prodMk continuous_fst) (limit_of_sub_tendstoInMeasure hX hXm he)
    (fun n ↦ (ha n).prodMk (hS n))
    (hb.prodMk (measurable_fst.comp_aemeasurable hX.aemeasurable_limit))
    (tendsto_const_nhds.congr fun n ↦ (measure_mono_null
      (fun w hw ↦ (hw ⟨a n w, clip_max _ _, rfl⟩).elim) measure_empty).symm) ?_
  filter_upwards [hu] with w hw t ht
  exact Prod.ext (hw t ht) rfl

/-- The unmarked case. -/
theorem compact_argmax (F : ℕ→Ω→C(T,ℝ)) (G : Ω'→C(T,ℝ))
    (a : ℕ→Ω→T) (b : Ω'→T) (ha : ∀ n,AEMeasurable (a n) P) (hb : AEMeasurable b Q)
    (hF : TendstoInDistribution F atTop G (fun _ ↦ P) Q)
    (hmax : ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : T,F n w (a n w)+ε<F n w t}) atTop (𝓝 0))
    (hu : ∀ᵐ w ∂Q,∀ t : T,IsMaxOn (G w : T→ℝ) univ t→t=b w) :
    TendstoInDistribution a atTop b (fun _ ↦ P) Q :=
  (marked_winner (S := fun _ _ ↦ (0:ℝ)) (F := F) (Z := fun w ↦ ((0:ℝ), G w))
    (hF.continuous_comp (g := fun f ↦ ((0:ℝ), f)) (continuous_const.prodMk continuous_id))
    ha hb hmax hu).continuous_comp continuous_fst

/-- The criterion and mark converge to an independent pair, and the
limiting maximizer is a measurable function of the criterion. -/
theorem marked_compact (G : ℕ→Ω→C(T,ℝ)) (S : ℕ→Ω→ℝ)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure ℝ)
    (hG : TendstoInDistribution (fun n w ↦ (G n w,S n w)) atTop id (fun _ ↦ P)
      ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)))
    (a : ℕ→Ω→T) (b : C(T,ℝ)→T)
    (ha : ∀ n,AEMeasurable (a n) P) (hb : Measurable b)
    (hmax : ∀ ε>0,Tendsto (fun n ↦ P {w | ∃ t : T,G n w (a n w)+ε<G n w t}) atTop (𝓝 0))
    (hu : ∀ᵐ (f : C(T,ℝ)) ∂(Q : Measure C(T,ℝ)),∀ t : T,IsMaxOn (f:T→ℝ) univ t→t=b f) :
    TendstoInDistribution (fun n w ↦ (a n w,S n w)) atTop
      (fun z : C(T,ℝ)×ℝ ↦ (b z.1,z.2)) (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (N : Measure ℝ)) :=
  marked_winner (S := S) (F := G) (Z := Prod.swap) (hG.continuous_comp continuous_swap) ha
    (hb.comp measurable_fst).aemeasurable hmax (Measure.quasiMeasurePreserving_fst.ae hu)

end Compact

section Window

/-- Bounded continuous test functions see the window approximation. -/
theorem window_test {E : Type*} [MetricSpace E] [SecondCountableTopology E]
    [MeasurableSpace E] [BorelSpace E]
    {X : ℕ→Ω→E} (hm : ∀ n,AEMeasurable (X n) P)
    {Y : ℝ→ℕ→Ω→E} {Q : ℝ→ProbabilityMeasure E}
    (hY : ∀ R>0,TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure E))
    (happrox : ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,P {w | X n w≠Y R n w}≤ENNReal.ofReal ε)
    (f : BoundedContinuousFunction E ℝ) (ε : ℝ) (hε : 0<ε) :
    ∀ᶠ R : ℝ in atTop, ∀ᶠ n : ℕ in atTop,
      |(∫ x,f x ∂(P.map (X n)))-(∫ x,f x ∂(Q R : Measure E))|≤ε := by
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
  rw [integral_map (hm n) f.continuous.aestronglyMeasurable]
  rw [Real.dist_eq] at hn'
  exact (abs_sub_le _ _ _).trans (by linarith)

/-- An eventually tight sequence approximable by converging window
statistics has a weak limit. The window laws converge to that same law.
The approximation here is equality outside a set of arbitrarily small
probability (as when an estimator lies within the window). Windows may
sit at any cofinal radii, and the statistic may be vector valued. -/
theorem limit_of_windows {E : Type*} [NormedAddCommGroup E] [ProperSpace E]
    [SecondCountableTopology E] [MeasurableSpace E] [BorelSpace E]
    (X : ℕ→Ω→E) (hm : ∀ n, AEMeasurable (X n) P)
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
  have htest_limit (L' : ProbabilityMeasure E) (hL' : MapClusterPt L' atTop μ)
      (f : BoundedContinuousFunction E ℝ) : Tendsto (fun R ↦ ∫ x,f x ∂(Q R : Measure E)) atTop
        (𝓝 (∫ x,f x ∂(L' : Measure E))) := by
    apply Metric.tendsto_nhds.mpr
    intro ε hε
    filter_upwards [window_test hm hY happrox f (ε/2) (half_pos hε)] with R hR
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
  refine ⟨hm,aemeasurable_id,?_⟩
  have hL : (⟨(L : Measure E).map id,inferInstance⟩ : ProbabilityMeasure E)=L := by apply Subtype.ext; simp
  rw [hL]
  apply ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mpr
  intro f
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  have h := ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp hQL f
  obtain ⟨R,hR,hR'⟩ := ((window_test hm hY happrox f (ε/3) (by positivity)).and
    (Metric.tendsto_nhds.mp h (ε/3) (by positivity))).exists
  filter_upwards [hR] with n hn
  change dist (∫ x,f x ∂(P.map (X n))) _ < ε
  rw [Real.dist_eq] at hR' ⊢
  exact (abs_sub_le _ _ _).trans_lt (by linarith)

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

/-- Exact window maximizers are near maximizers for every slack. -/
theorem window_near_of_exact {X : ℕ→Ω→ℝ} {G : ℕ→Ω→C(K,ℝ)} {R : ℝ}
    (h : Tendsto (fun n ↦ P {w | ∃ t : K, R*(t:ℝ)=X n w ∧
      ¬IsMaxOn (G n w : K→ℝ) univ t}) atTop (𝓝 0)) :
    ∀ ε>0, Tendsto (fun n ↦ P {w | ∃ t s : K, R*(t:ℝ)=X n w ∧ G n w t+ε<G n w s}) atTop (𝓝 0) :=
  fun ε hε ↦ tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ zero_le)
    fun _ ↦ measure_mono fun _ ⟨t, s, he, hs⟩ ↦
      ⟨t, he, fun hm ↦ absurd (hm (mem_univ s)) (not_le.mpr (by linarith))⟩

/-- **Window argmax continuous mapping.** A tight real estimator that
nearly maximizes, on each window `R • K`, a criterion converging jointly
with a mark to an independent pair with a unique limiting maximizer, has
the limit of the window argmax laws as its law, jointly with the mark. -/
theorem marked_window_argmax (X : ℕ→Ω→ℝ) (hm : ∀ n,AEMeasurable (X n) P)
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
      exact (((hm n).div_const R).aestronglyMeasurable.restrict.piecewise hA'
        (measurable_subtype_coe.comp_aemeasurable (ha.comp_aemeasurable
          (measurable_fst.comp_aemeasurable ((hG R hR).forall_aemeasurable n)))).aestronglyMeasurable.restrict).aemeasurable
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
    apply marked_compact (G R) S (Q R) N (hG R hR) _ a (hu R hR) ha (hMax R hR)
    filter_upwards [huniq R hR] with f hf t ht
    exact hf t (a f) ht (hA f)
  let Y (R : ℝ) (n : ℕ) (w : Ω) := R*(u R n w:ℝ)
  let H (R : ℝ) := (Q R).map (fun f ↦ R*(a f:ℝ))
  have hf (R : ℝ) : Measurable (fun f : C(K,ℝ) ↦ R*(a f:ℝ)) :=
    (continuous_subtype_val.const_mul R).measurable.comp ha
  have hY (R : ℝ) (hR : 0<R) : TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (H R : Measure ℝ) := by
    refine law_congr ((hU R hR).continuous_comp (g:=fun z : K×ℝ ↦ R*(z.1:ℝ))
      ((continuous_subtype_val.comp continuous_fst).const_mul R)) aemeasurable_id ?_
    change ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map ((fun f ↦ R*(a f:ℝ)) ∘ Prod.fst) = _
    rw [← Measure.map_map (hf R) measurable_fst,Measure.map_fst_prod]
    simp [H]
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
  let V (R : ℝ) := (H R).prod N
  have hV : Tendsto V atTop (𝓝 (L.prod N)) :=
    ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp (hH.prodMk_nhds tendsto_const_nhds)
  have hY' (R : ℝ) (hR : 0<R) : TendstoInDistribution (fun n w ↦ (Y R n w,S n w)) atTop id (fun _ ↦ P)
      (V R : Measure (ℝ×ℝ)) := by
    refine law_congr ((hU R hR).continuous_comp (g:=fun z : K×ℝ ↦ (R*(z.1:ℝ),z.2))
      (((continuous_subtype_val.comp continuous_fst).const_mul R).prodMk continuous_snd))
      aemeasurable_id ?_
    change ((Q R : Measure C(K,ℝ)).prod (N : Measure ℝ)).map (Prod.map (fun f ↦ R*(a f:ℝ)) id) = _
    rw [← Measure.map_prod_map _ _ (hf R) measurable_id,Measure.map_id,Measure.map_id]
    rfl
  have hf := window_transfer (fun n w ↦ (X n w,S n w)) (fun n ↦ (hm n).prodMk (hs n))
    (fun R n w ↦ (Y R n w,S n w)) V (L.prod N) hY' hV
    (fun ε hε ↦ (happ ε hε).mono fun R hR ↦ hR.mono fun n hn ↦ by simpa using hn)
  exact ⟨a,L,ha,hA,hf,hH⟩

/-- The unmarked case. -/
theorem window_argmax (X : ℕ→Ω→ℝ) (hm : ∀ n, AEMeasurable (X n) P)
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
  let N : ProbabilityMeasure ℝ := ⟨Measure.dirac 0,inferInstance⟩
  obtain ⟨a,L,ha,hA,hL,hH⟩ := marked_window_argmax X hm ht (fun _ _ ↦ 0)
    (fun _ ↦ aemeasurable_const) N G Q
    (fun R hR ↦ law_congr ((hG R hR).continuous_comp (g:=fun f : C(K,ℝ) ↦ (f,(0:ℝ)))
      (continuous_id.prodMk continuous_const)) aemeasurable_id
      (by simp [N,Measure.prod_dirac])) huniq hmax
  exact ⟨a,L,ha,hA,law_congr (hL.continuous_comp continuous_fst) aemeasurable_id
    (by simp [N,Measure.map_fst_prod]),hH⟩

end Window

end Asymptotics.Argmax
end
