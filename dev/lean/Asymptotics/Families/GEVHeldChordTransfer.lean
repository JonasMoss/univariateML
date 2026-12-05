module

public import Asymptotics.Families.GEVHeldChordLAN
import all Asymptotics.Families.GEVHeldChordLAN
import all Asymptotics.Endpoint.GEVGlobal
import all Asymptotics.Endpoint.GEVCriticalGlobal
import all Asymptotics.Threshold.Extreme

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix
namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Common localization interface for the fractional and critical
edge experiments. The fractional experiment uses one extreme, the
critical one a clearance event and the divergent inverse-square sum. -/
structure HeldChordEdgeControl {a α : ℝ} (s : IIDSample P (distanceLaw a α))
    (r : ℕ→ℝ) where
  statistic : ℕ→Ω→ℝ
  tight : BoundedInProbability P statistic
  measurable_statistic : ∀ n,AEMeasurable (statistic n) P
  bad : ℝ→ℝ→ℕ→Set Ω
  null_bad : ∀ R ε n,NullMeasurableSet (bad R ε n) P
  bad_limit : ∀ R>0,∀ ε>0,Tendsto (fun n ↦ P (bad R ε n)) atTop (𝓝 0)
  L : ℝ→ℝ→ℝ
  L_pos : ∀ R>0,∀ ε>0,0<L R ε
  localize : ∀ {n : ℕ} (hn : 0<n) (ω : Ω) {R ε c ζ : ℝ},
    0<R → 0<ε → 0<c → 0<r n →
    ω∉bad R ε n → |statistic n ω|≤R →
    ∀ (K : Set Param) (h q : Param), Convex ℝ K →
    (∀ z∈K,0<z.2.2 ∧ ∀ i<n,0<z.1+s.obs i ω) →
    h∈K → q∈K → r n*|h.1|≤R →
    (∑ i ∈ Finset.range n,localLog (s.obs i ω) h) ≤
      ∑ i ∈ Finset.range n,localLog (s.obs i ω) q →
    (∀ z∈K,∀ p : Param,
      c*((∑ i ∈ Finset.range n,((z.1+s.obs i ω)⁻¹)^2)*p.1^2+
        (n:ℝ)*(p.2.1^2+p.2.2^2))≤
        ∑ i ∈ Finset.range n,lineCurvature (s.obs i ω) z p) →
    (∀ t : ℝ,0≤t → |∑ i ∈ Finset.range n,lineScore (s.obs i ω) h (t • (q-h)) 0|≤
      ζ*mixedNorm (r n) (Real.sqrt n) (t • (q-h))) →
    ζ*ε<c*ε^2/(2*L R ε) →
    mixedNorm (r n) (Real.sqrt n) (q-h)<ε

noncomputable def heldChord_fractional_edge {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) :
    HeldChordEdgeControl s (Edge.scale (coefficient a α) α) where
  statistic n ω := Edge.scale (coefficient a α) α n*Threshold.sampleMin s n ω
  tight := minimum_scaled_tight ha hα s
  measurable_statistic n := (Threshold.aemeasurable_sampleMin s n).const_mul _
  bad _ _ _ := ∅
  null_bad _ _ _ := MeasurableSet.empty.nullMeasurableSet
  bad_limit _ _ _ _ := by simp
  L R ε := max 1 ((2*R+ε)^2)
  L_pos _ _ _ _ := zero_lt_one.trans_le (le_max_left _ _)
  localize := by
    intro n hn ω R ε c ζ hR hε hc hr _ hT K h q hK hfeas hh hq hH hmax hcurv hscore hsmall
    let r := Edge.scale (coefficient a α) α n
    have hmin : ∃ j < n,r*(h.1+s.obs j ω)≤2*R := by
      have hmin_eq := Threshold.sampleMin_eq_fin s hn ω
      letI : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
      have hmem := Finset.min'_mem (Finset.univ.image (fun i : Fin n ↦ s.obs i ω))
        (Finset.univ_nonempty.image _)
      obtain ⟨j,_,hj⟩ := Finset.mem_image.mp hmem
      have hj' : s.obs j ω=Threshold.sampleMin s n ω := hj.trans hmin_eq.symm
      change |r*Threshold.sampleMin s n ω|≤R at hT
      rw [← hj',abs_mul,abs_of_pos hr] at hT
      refine ⟨j,j.isLt,?_⟩
      nlinarith only [hH,hT,mul_le_mul_of_nonneg_left (le_abs_self h.1) hr.le,
        mul_le_mul_of_nonneg_left (le_abs_self (s.obs j ω)) hr.le]
    exact heldChord_fractional_localization hn (fun i ↦ s.obs i ω) K hK hfeas hr hc
      (show 0<2*R by positivity) hε h q hh hq hmax hcurv hmin hscore hsmall

noncomputable def heldChord_critical_edge {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) :
    HeldChordEdgeControl s criticalRate where
  statistic _ _ := 0
  tight := by
    intro η hη
    exact ⟨0,le_rfl,Eventually.of_forall fun _ ↦ by simpa using hη⟩
  measurable_statistic _ := aemeasurable_const
  bad R ε n := {ω | ∃ i : Fin n,s.obs i ω≤(R+ε)/criticalRate n} ∪
    {ω | (∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(criticalRate n)^2<coefficient a 2/2}
  null_bad R ε n := by
    apply NullMeasurableSet.union
    · have he : {ω | ∃ i : Fin n,s.obs i ω≤(R+ε)/criticalRate n} =
          ⋃ i : Fin n,{ω | s.obs i ω≤(R+ε)/criticalRate n} := by ext ω; simp
      rw [he]
      exact NullMeasurableSet.iUnion fun i ↦ nullMeasurableSet_le (s.law i).aemeasurable aemeasurable_const
    · apply nullMeasurableSet_lt _ aemeasurable_const
      exact (Finset.aemeasurable_fun_sum _ (fun i _ ↦ (s.law i).aemeasurable.inv.pow_const 2)).div_const _
  bad_limit R hR ε hε := by
    let := distanceLaw_probability (α:=2) ha
    let k := coefficient a 2
    have hk : 0<k := (edgeLaw ha (by norm_num : (0:ℝ)<2)).coefficient_pos
    let Clear n := {ω | ∃ i : Fin n,s.obs i ω≤(R+ε)/criticalRate n}
    let Qbad n := {ω | (∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(criticalRate n)^2<k/2}
    have hClear : Tendsto (fun n ↦ P (Clear n)) atTop (𝓝 0) := by
      have h := Edge.Gaussian.critical_clearance (edgeLaw ha (by norm_num : (0:ℝ)<2)) s (R+ε) (by positivity)
      have hh := ENNReal.tendsto_ofReal h
      rw [ENNReal.ofReal_zero] at hh
      exact hh.congr fun n ↦ ENNReal.ofReal_toReal (measure_ne_top _ _)
    have hQbad : Tendsto (fun n ↦ P (Qbad n)) atTop (𝓝 0) := by
      have h := tendstoInMeasure_iff_norm.mp (Edge.Gaussian.critical_square_lln
        (edgeLaw ha (by norm_num : (0:ℝ)<2)) (edgeDensity ha (by norm_num : (1:ℝ)<2)) s) (k/2) (by positivity)
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
      intro n
      apply measure_mono
      intro ω hw
      change (∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(criticalRate n)^2<k/2 at hw
      change k/2≤‖(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(criticalRate n)^2-k‖
      rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
      linarith
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (by simpa only [zero_add] using hClear.add hQbad) (fun _ ↦ bot_le) (fun _ ↦ measure_union_le _ _)
  L _ _ := max 1 (8/coefficient a 2)
  L_pos _ _ _ _ := zero_lt_one.trans_le (le_max_left _ _)
  localize := by
    intro n hn ω R ε c ζ hR hε hc hr hd _ K h q hK hfeas hh hq hH hmax hcurv hscore hsmall
    let k := coefficient a 2
    have hk : 0<k := (edgeLaw ha (by norm_num : (0:ℝ)<2)).coefficient_pos
    have hclear (i : ℕ) (hi : i<n) : (R+ε)/criticalRate n≤s.obs i ω := by
      by_contra! h
      exact hd (Or.inl ⟨⟨i,hi⟩,h.le⟩)
    have hcrit : k/2≤(∑ i∈Finset.range n,(s.obs i ω)⁻¹^2)/(criticalRate n)^2 :=
      le_of_not_gt (fun h ↦ hd (Or.inr h))
    have hcrit' : k*(criticalRate n)^2/2≤∑ i∈Finset.range n,(s.obs i ω)⁻¹^2 := by
      have h := (le_div_iff₀ (sq_pos_of_pos hr)).mp hcrit
      linarith
    exact heldChord_critical_localization hn (fun i ↦ s.obs i ω) K hK hfeas hr hc hR hε
      h q hh hq hmax hcurv hk hH hclear hcrit' hscore hsmall

/-- Boundedness in probability of products, used for the four comparison
statistics simultaneously. -/
theorem heldChord_tight_prod {A B : Type*} [NormedAddCommGroup A] [NormedAddCommGroup B]
    {U : ℕ→Ω→A} {V : ℕ→Ω→B} (hU : BoundedInProbability P U) (hV : BoundedInProbability P V) :
    BoundedInProbability P (fun n ω ↦ (U n ω,V n ω)) := by
  intro η hη
  have hh : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hU (η/2) hh
  obtain ⟨T,hT,hTt⟩ := hV (η/2) hh
  refine ⟨max R T,hR.trans (le_max_left _ _),?_⟩
  filter_upwards [hRt,hTt] with n hn1 hn2
  apply (measure_mono (t:={ω | R<‖U n ω‖}∪{ω | T<‖V n ω‖}) ?_).trans_lt
    ((measure_union_le _ _).trans_lt (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hn1 hn2))
  intro ω hw
  change max R T<‖(U n ω,V n ω)‖ at hw
  rw [Prod.norm_def,lt_max_iff] at hw
  exact hw.elim (fun h ↦ Or.inl ((le_max_left _ _).trans_lt h))
    (fun h ↦ Or.inr ((le_max_right _ _).trans_lt h))

theorem heldChordDomain_subset (a α : ℝ) (hold : Bool) : heldChordDomain a α hold⊆fitDomain := by
  cases hold <;> exact fun _ h ↦ h.1

theorem heldChordDomain_truth {a α : ℝ} (ha : 0<a) (hα : 1<α) (hold : Bool) :
    unchart (0,a,α)∈heldChordDomain a α hold := by
  cases hold
  · exact ⟨truth_mem ha hα,by simp [unchart]⟩
  · exact ⟨truth_mem ha hα,rfl⟩

set_option maxHeartbeats 400000 in
/-- Actual restricted estimator transfer to the feasible constrained
oracle. Both reported-coordinate holds, and both nonregular endpoint
rates, use the same chord argument. -/
theorem heldChord_log_oracle_transfer {a α : ℝ} (ha : 0<a) (hα : 1<α) (hα2 : α≤2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param) (hold : Bool)
    (hm : HeldChordFits (heldChordDomain a α hold) s m)
    (b : EstimatorSequence Ω ℝ) (hb : EndpointOracle s b)
    (r : ℕ→ℝ) (hrInf : Tendsto r atTop atTop)
    (hratio : Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/r n) atTop (𝓝 0))
    (hbT : BoundedInProbability P (fun n ω ↦ r n*b.estimate n ω))
    (edge : HeldChordEdgeControl s r) :
    TendstoInMeasure P (fun n ω ↦ mixedNorm (r n) (Real.sqrt n)
      (logChart (m.estimate n ω)-heldChordOracle ha hα s b hold n ω)) atTop (fun _ ↦ 0) := by
  let := distanceLaw_probability (α:=α) ha
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let t : Param := (0,Real.log a,α)
  let X n ω := logChart (m.estimate n ω)
  let H := heldChordOracle ha hα s b hold
  let θ := heldChordTheta ha hα s hold
  let G := heldChordSourceG ha hα s b hold
  let W := heldChordSourceTangent a α (heldChordV a α hold)
  let O n ω := (r n*b.estimate n ω,θ n ω,G n ω,edge.statistic n ω)
  let Y n ω := mixedNorm (r n) (N n) (X n ω-H n ω)
  have hα0 : 0<α := by linarith
  have hNInf : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  have hX : TendstoInMeasure P X atTop (fun _ ↦ t) := by
    cases hold
    · exact heldLocation_consistency ha hα s m hm
    · exact heldScale_consistencyGEV ha hα s m hm
  have hctrl := heldChordOracle_controls ha hα hα2 s b hold r hrInf hratio hbT
  have hO : BoundedInProbability P O :=
    heldChord_tight_prod hbT (heldChord_tight_prod (heldChordTheta_tight ha hα s hold)
      (heldChord_tight_prod hctrl.1 edge.tight))
  have hgeom : ∃ δ > 0, δ<(α-1)/2 ∧ ∃ c>0,∀ᵐ ω ∂P,∀ᶠ n in atTop,
      0<n ∧ ∀ q p : Param,dist q t≤δ → (∀ i<n,0<q.1+s.obs i ω) →
        c*(n:ℝ)*(p.1^2+p.2.1^2+p.2.2^2)≤∑ i∈Finset.range n,lineCurvature (s.obs i ω) q p ∧
        c*((∑ i∈Finset.range n,((q.1+s.obs i ω)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2))≤
          ∑ i∈Finset.range n,lineCurvature (s.obs i ω) q p := by
    rcases lt_or_eq_of_le hα2 with hlt|heq
    · exact uniform_lineCurvature_mixed ha hα hlt s
    · subst α
      exact critical_uniform_lineCurvature_mixed ha s
  have hsmooth : ∃ δ>0,∃ C>0,∀ᵐ ω ∂P,∀ᶠ n in atTop,∀ q : Param,
      dist q t≤δ → (∀ i<n,0<q.1+s.obs i ω) →
      (∑ i∈Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω))≤C*(n:ℝ) ∧
      (∑ i∈Finset.range n,Real.exp (q.2.2*(Real.log (q.1+s.obs i ω)-q.2.1))/(q.1+s.obs i ω)*
        |Real.log (q.1+s.obs i ω)-q.2.1|)≤C*(n:ℝ) := by
    rcases lt_or_eq_of_le hα2 with hlt|heq
    · exact uniform_smooth_cross ha hα hlt s
    · subst α
      exact critical_uniform_smooth_cross ha s
  obtain ⟨δ1,hδ1,hδ1',c,hc,hcurv⟩ := hgeom
  obtain ⟨δ2,hδ2,C,hC,hsm⟩ := hsmooth
  let γ := (α-1)/2
  have hγ : 0<γ := by dsimp [γ]; linarith
  let C0 := |∫ d,d⁻¹ ∂distanceLaw a α|+1
  have hC0 : 0<C0 := by dsimp [C0]; positivity
  have hV0 : ∀ᵐ ω ∂P,∀ᶠ n in atTop,∑ i∈Finset.range n,(s.obs i ω)⁻¹≤C0*(n:ℝ) := by
    have hh := s.empiricalMean_tendsto_ae (measurable_id.inv) (inverse_distance_integrable ha hα)
    filter_upwards [hh] with ω hw
    have hi : (∫ d,d⁻¹ ∂distanceLaw a α)<C0 := by dsimp [C0]; linarith [le_abs_self (∫ d,d⁻¹ ∂distanceLaw a α)]
    filter_upwards [hw.eventually (Iio_mem_nhds hi),eventually_gt_atTop (0:ℕ)] with n hn hn0
    change empiricalMean s (fun d ↦ d⁻¹) n ω<C0 at hn
    unfold empiricalMean at hn
    rw [smul_eq_mul,← div_eq_inv_mul] at hn
    exact ((div_lt_iff₀ (Nat.cast_pos.mpr hn0)).mp hn).le
  have hsupp : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p:=fun d ↦ 0<d) (by fun_prop)).mpr (edgeLaw ha hα0).distance_pos
  have hmaxall : ∀ᵐ ω ∂P,∀ n>1,
      (m.estimate n ω∈heldChordDomain a α hold ∧ IsMaxOn
        (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) (heldChordDomain a α hold) (m.estimate n ω)) ∧
      IsMaxOn (fun e ↦ ∏ i : Fin n,distanceDensity a α (e+s.obs i ω)) univ (b.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 1<n
    · filter_upwards [hm n (by omega),hb n (by omega)] with ω h1 h2
      exact fun _ ↦ ⟨h1,h2⟩
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  have hhalf : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hquarter : 0<η/2/2 := ENNReal.div_pos_iff.mpr ⟨hhalf.ne',by simp⟩
  have heighth : 0<η/2/2/2 := ENNReal.div_pos_iff.mpr ⟨hquarter.ne',by simp⟩
  obtain ⟨RO,hRO,hOt⟩ := hO (η/2) hhalf
  let R := RO+1
  have hR : 0<R := by dsimp [R]; linarith
  have hRO' : RO≤R := by dsimp [R]; linarith
  let K := (1+2/a)*R
  have hK : 0<K := by positivity
  have hKR : R≤K := by dsimp [K]; nlinarith [mul_nonneg (show 0≤2/a by positivity) hR.le]
  let ζ := c*ε/(4*edge.L R ε)
  have hLedge := edge.L_pos R hR ε hε
  have hζ : 0<ζ := by dsimp [ζ]; positivity
  let δ := min δ1 (min δ2 (min γ (min (a/2) (min 1 (ζ/(12*R))))))
  have hδ : 0<δ := lt_min hδ1 (lt_min hδ2 (lt_min hγ
    (lt_min (half_pos ha) (lt_min one_pos (by positivity)))))
  have hδ1' : δ≤δ1 := min_le_left _ _
  have hδ2' : δ≤δ2 := (min_le_right _ _).trans (min_le_left _ _)
  have hδγ : δ≤γ := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hδa : δ≤a/2 := (min_le_right _ _).trans ((min_le_right _ _).trans
    ((min_le_right _ _).trans (min_le_left _ _)))
  have hδOne : δ≤1 := (min_le_right _ _).trans ((min_le_right _ _).trans
    ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))))
  have hδζ : δ≤ζ/(12*R) := (min_le_right _ _).trans ((min_le_right _ _).trans
    ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))))
  have hδsmall : 3*R*δ≤ζ/4 := by
    have hh := (le_div_iff₀ (show 0<12*R by positivity)).mp hδζ
    linarith only [hh,mul_comm R δ]
  have hshape (q : Param) (hq : dist q t<δ) : 1+γ≤q.2.2 ∧ q.2.2≤3 := by
    have hh := abs_lt.mp (logChart_coord_bound hq).2.2
    constructor <;> dsimp [γ] at * <;> linarith
  let L := C0+3*C/γ+13*C
  have hL : 0<L := by positivity
  have hs : Tendsto (fun n ↦ (4*L*K+6*R/a)*(N n/r n)) atTop (𝓝 0) := by
    simpa only [mul_zero] using hratio.const_mul (4*L*K+6*R/a)
  have hsmallN : Tendsto (fun n ↦ R/N n) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp hNInf).const_mul R
  have hmin : 0<min (a/2) (min ((α-1)/2) 1) := by positivity
  let A n := {ω | δ≤dist (X n ω) t}
  let B n := {ω | R<‖O n ω‖}
  let D n := edge.bad R ε n
  let Cbad n := {ω | ζ/4≤|⟪G n ω,W⟫|}
  let F n := {ω | ε≤‖Y n ω‖}
  let J n := F n \ ((A n∪Cbad n)∪(D n∪B n))
  have hA : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := (tendstoInMeasure_iff_dist.mp hX) δ hδ
  have hCbad : Tendsto (fun n ↦ P (Cbad n)) atTop (𝓝 0) := by
    simpa only [Real.norm_eq_abs,sub_zero] using
      (tendstoInMeasure_iff_norm.mp hctrl.2) (ζ/4) (by positivity)
  have hD := edge.bad_limit R hR ε hε
  have hXm (n : ℕ) : Measurable (X n) := by
    have h := m.measurable_estimate n
    unfold X logChart chart
    fun_prop
  have hOm (n : ℕ) : AEMeasurable (O n) P :=
    ((b.measurable_estimate n).const_mul (r n)).aemeasurable.prodMk
      ((heldChordTheta_measurable ha hα s hold n).prodMk
        ((heldChordSourceG_measurable ha hα s b hold n).prodMk (edge.measurable_statistic n)))
  have hF (n : ℕ) : NullMeasurableSet (F n) P := by
    have hy : AEMeasurable (Y n) P := by
      have hh := (hXm n).aemeasurable.sub (heldChordOracle_measurable ha hα s b hold n)
      have hM : Measurable (mixedNorm (r n) (N n) : Param→ℝ) := by unfold mixedNorm; fun_prop
      exact hM.comp_aemeasurable hh
    exact nullMeasurableSet_le aemeasurable_const hy.norm
  have hJm (n : ℕ) : NullMeasurableSet (J n) P := by
    have hproj : AEMeasurable (fun ω ↦ ⟪G n ω,W⟫) P :=
      (heldChordSourceG_measurable ha hα s b hold n).inner aemeasurable_const
    have habs : AEMeasurable (fun ω ↦ |⟪G n ω,W⟫|) P := by
      simpa only [Real.norm_eq_abs] using hproj.norm
    exact (hF n).diff (((nullMeasurableSet_le aemeasurable_const ((hXm n).aemeasurable.dist aemeasurable_const)).union
      (nullMeasurableSet_le aemeasurable_const habs)).union
      ((edge.null_bad R ε n).union (nullMeasurableSet_lt aemeasurable_const (hOm n).norm)))
  have hJev : ∀ᵐ ω ∂P,∀ᶠ n in atTop,ω∉J n := by
    filter_upwards [hcurv,hsm,hV0,hsupp,hmaxall] with ω hwcur hwsmooth hwV hwpos hwmax
    filter_upwards [hwcur,hwsmooth,hwV,eventually_gt_atTop (1:ℕ),
      hrInf.eventually (eventually_gt_atTop (R/δ)),hrInf.eventually (eventually_gt_atTop (0:ℝ)),
      hNInf.eventually (eventually_gt_atTop (K/δ)),
      hratio.eventually (Iio_mem_nhds (show 0<(1:ℝ) by norm_num)),
      hs.eventually (Iio_mem_nhds (show 0<ζ/4 by positivity)),
      hsmallN.eventually (Iio_mem_nhds hmin)] with n hc' hsm' hV hn hrlarge hr hNlarge hratio' hsmall hsmallN'
    intro hbad
    have hF' : ε≤‖Y n ω‖ := hbad.1
    have hnear : dist (X n ω) t<δ := lt_of_not_ge fun h ↦ hbad.2 (Or.inl (Or.inl h))
    have htan : |⟪G n ω,W⟫|≤ζ/4 := (lt_of_not_ge fun h ↦ hbad.2 (Or.inl (Or.inr h))).le
    have hD' : ω∉D n := fun h ↦ hbad.2 (Or.inr (Or.inl h))
    have hOb : ‖O n ω‖≤R := le_of_not_gt fun h ↦ hbad.2 (Or.inr (Or.inr h))
    have hn0 : 0<n := by omega
    have hN : 0<N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    have hrn : N n≤r n := by simpa only [one_mul] using ((div_lt_iff₀ hr).mp hratio').le
    let e := b.estimate n ω
    let β := α+(N n)⁻¹*θ n ω
    let w := (H n ω).2.1
    have hO' : max (|r n*e|) (max |θ n ω| (max ‖G n ω‖ |edge.statistic n ω|))≤R := by
      simpa only [O,Prod.norm_def,Real.norm_eq_abs] using hOb
    have heR : r n*|e|≤R := by
      have h := (le_max_left _ _).trans hO'
      rw [abs_mul,abs_of_pos hr] at h
      exact h
    have hθR : |θ n ω|≤R := (le_max_left _ _).trans ((le_max_right _ _).trans hO')
    have hGnorm : ‖G n ω‖≤R := (le_max_left _ _).trans ((le_max_right _ _).trans ((le_max_right _ _).trans hO'))
    have hT : |edge.statistic n ω|≤R := (le_max_right _ _).trans ((le_max_right _ _).trans ((le_max_right _ _).trans hO'))
    have hcand := heldChord_candidate_bounds ha hα hα2 hN hrn hR.le heR hθR hsmallN' hold
    have hβ1 : 1<β := hcand.1.1
    have hβ3 : β≤3 := hcand.1.2.1.le
    have hea : 0<a+e := hcand.1.2.2
    have hwR : N n*|w-Real.log a|≤K := hcand.2.2.1
    have hβR : N n*|β-α|≤R := hcand.2.2.2.1
    have heδ : |e|<δ := by
      have hh := (div_lt_iff₀ hδ).mp hrlarge
      exact lt_of_mul_lt_mul_left (by nlinarith only [heR,hh]) hr.le
    have hwδ : |w-Real.log a|<δ := by
      have hh := (div_lt_iff₀ hδ).mp hNlarge
      exact lt_of_mul_lt_mul_left (by nlinarith only [hwR,hh]) hN.le
    have hβδ : |β-α|<δ := by
      have hh := (div_lt_iff₀ hδ).mp hNlarge
      exact lt_of_mul_lt_mul_left (by nlinarith only [hβR,hh,hKR]) hN.le
    have hfit := (hwmax n hn).1
    have hefit := (hwmax n hn).2
    have hpD := heldChordDomain_subset a α hold hfit.1
    have hβm : 1<(X n ω).2.2 := by linarith [(hshape _ hnear).1,hγ]
    have hξm : (m.estimate n ω).2.2<0 := by
      by_contra! h
      have hh : -1/(m.estimate n ω).2.2≤0 := div_nonpos_of_nonpos_of_nonneg (by norm_num) h
      change 1 < -1/(m.estimate n ω).2.2 at hβm
      linarith
    have hfm := heldChord_fit_feasible ha hα (fun i ↦ s.obs i ω) (fun i _ ↦ hwpos i)
      (m.estimate n ω) hpD hξm hβm (heldChordDomain a α hold)
      (heldChordDomain_truth ha hα hold) hfit.2
    obtain ⟨hfe,hE⟩ := endpoint_oracle_stationary ha hα hn0 (fun i ↦ s.obs i ω) (fun i _ ↦ hwpos i) hefit
    let Kbox : Set Param := Metric.ball t δ ∩ {q : Param | ∀ i<n,0<q.1+s.obs i ω}
    have hKbox := feasibleBox_convex (fun i ↦ s.obs i ω) n t δ
    have hKb : (e,Real.log a,α)∈Kbox :=
      ⟨logChart_dist_of_coords heδ (by simpa using hδ) (by simpa using hδ),hfe⟩
    have hKv : (0,w,β)∈Kbox :=
      ⟨logChart_dist_of_coords (by simpa using hδ) hwδ hβδ,fun i _ ↦ by simpa using hwpos i⟩
    have hH' : H n ω=(e,w,β) := by
      apply Prod.ext
      · exact heldChordCandidate_fst a α hold e β
      · apply Prod.ext
        · rfl
        · exact heldChordCandidate_shape a α hold e β
    have hKh : (e,w,β)∈Kbox := ⟨logChart_dist_of_coords heδ hwδ hβδ,hfe⟩
    have hKm : X n ω∈Kbox := ⟨hnear,hfm⟩
    have hKfeas (q : Param) (hq : q∈Kbox) : (1+γ≤q.2.2 ∧ q.2.2≤3) ∧ ∀ i<n,0<q.1+s.obs i ω :=
      ⟨hshape _ hq.1,hq.2⟩
    have hS (q : Param) (hq : q∈Kbox) :=
      hsm' q ((show dist q t<δ from hq.1).le.trans hδ2') hq.2
    have hfitComp := heldChord_fit_log_compare (fun i ↦ s.obs i ω) (m.estimate n ω) (H n ω)
      hpD hξm hβm hfm (by rw [hH']; exact hβ1) (by rw [hH']; exact hfe)
      (heldChordDomain a α hold) (heldChordCandidate_feasible ha hα0 hea hβ1 hold) hfit.2
    rw [hH'] at hfitComp
    have hXrep := heldChord_chart_candidate ha hα0 hold hfit.1 hξm
    have hscore (τ : ℝ) (hτ : 0≤τ) :
        |∑ i∈Finset.range n,lineScore (s.obs i ω) (e,w,β) (τ • (X n ω-(e,w,β))) 0|≤
          ζ*mixedNorm (r n) (N n) (τ • (X n ω-(e,w,β))) := by
      let p := τ • (X n ω-(e,w,β))
      let M := mixedNorm (r n) (N n) p
      have hM : 0≤M := (mul_nonneg hr.le (abs_nonneg p.1)).trans (mixedNorm_coords (r:=r n) (N:=N n) p).1
      have hcross := heldChord_cross_residual_bound (fun i ↦ s.obs i ω) Kbox hKbox
        hγ hC.le hC0.le hKfeas hS e (Real.log a) α w β hKb hKv hKh hV hE p
      have hcross' := hcross.trans (scaled_hybrid_bound hn0 hr hL.le hK.le
        e (w-Real.log a) (β-α) p (heR.trans hKR) hwR (hβR.trans hKR))
      have hdir := heldChord_direction_bound hn0 (fun i ↦ s.obs i ω) (fun i _ ↦ hwpos i)
        ha hα hN hr hR.le hδ hδa (show 0≤ζ/4 by positivity) hβ1 hβ3 hβm heδ
        (logChart_coord_bound hnear).1 hβδ (logChart_coord_bound hnear).2.2 hold
        hwδ (G n ω) (by
          unfold G heldChordSourceG normalizedScore
          simp only [heldChordOracle,heldChordCandidate_shape]
          rfl) hGnorm htan τ hτ
      have hdir' : |∑ i∈Finset.range n,nuisanceScoreLog (s.obs i ω) (0,w,β) p.2.1 p.2.2|≤
          (ζ/4+R*(3*δ+(6/a)*(N n/r n)))*M := by
        dsimp only at hdir
        rw [← hXrep,show heldChordCandidate a α hold e β=(e,w,β) from hH'] at hdir
        exact hdir
      let S := ∑ i∈Finset.range n,lineScore (s.obs i ω) (e,w,β) p 0
      let V := ∑ i∈Finset.range n,nuisanceScoreLog (s.obs i ω) (0,w,β) p.2.1 p.2.2
      have hsmall' : (4*L*K*(N n/r n))+(ζ/4+R*(3*δ+(6/a)*(N n/r n)))≤ζ := by
        change (4*L*K+6*R/a)*(N n/r n)<ζ/4 at hsmall
        have heq : 4*L*K*(N n/r n)+(ζ/4+R*(3*δ+(6/a)*(N n/r n)))=
            (4*L*K+6*R/a)*(N n/r n)+ζ/4+3*R*δ := by ring
        rw [heq]
        linarith only [hsmall,hδsmall,hζ]
      change |S|≤ζ*M
      calc
        _ ≤ |S-V|+|V| := by simpa only [sub_add_cancel] using abs_add_le (S-V) V
        _ ≤ (4*L*K*(N n/r n))*M+(ζ/4+R*(3*δ+(6/a)*(N n/r n)))*M :=
          add_le_add hcross' hdir'
        _ ≤ _ := by rw [← add_mul]; exact mul_le_mul_of_nonneg_right hsmall' hM
    have hζsmall : ζ*ε<c*ε^2/(2*edge.L R ε) := by
      calc
        _ = c*ε^2/(4*edge.L R ε) := by dsimp [ζ]; ring
        _ < _ := div_lt_div_of_pos_left (by positivity) (by positivity) (by nlinarith)
    have hloc := edge.localize hn0 ω hR hε hc hr hD' hT Kbox (e,w,β) (X n ω) hKbox
      (fun q hq ↦ ⟨by linarith [(hKfeas _ hq).1.1,hγ],hq.2⟩)
      hKh hKm heR hfitComp
      (fun q hq p ↦ (hc'.2 q p ((show dist q t<δ from hq.1).le.trans hδ1') hq.2).2)
      hscore hζsmall
    have hY0 : 0≤Y n ω := (mul_nonneg hr.le (abs_nonneg _)).trans (mixedNorm_coords (r:=r n) (N:=N n) (X n ω-H n ω)).1
    rw [Real.norm_of_nonneg hY0] at hF'
    change ε≤mixedNorm (r n) (N n) (X n ω-H n ω) at hF'
    rw [hH'] at hF'
    exact (not_lt_of_ge hF') hloc
  have hJlim : Tendsto (fun n ↦ P (J n)) atTop (𝓝 0) := by
    have h := GPDJoint.failure_tendsto_of_ae_eventually (G:=fun n ↦ (J n)ᶜ)
      (fun n ↦ (hJm n).compl) hJev
    simpa only [compl_compl] using h
  filter_upwards [hA.eventually (Iio_mem_nhds heighth),hCbad.eventually (Iio_mem_nhds heighth),
    hD.eventually (Iio_mem_nhds heighth),hJlim.eventually (Iio_mem_nhds heighth),hOt]
    with n hAt hCt hDt hJt hOt'
  have hBt : P (B n)<η/2 := (measure_mono (fun ω h ↦ hRO'.trans_lt h)).trans_lt hOt'
  have hAC : P (A n∪Cbad n)<η/2/2 := (measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hAt hCt)
  have hDJ : P (D n∪J n)<η/2/2 := (measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hDt hJt)
  have hAll : P ((A n∪Cbad n)∪(D n∪J n))<η/2 := (measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hAC hDJ)
  have hsub : F n⊆((A n∪Cbad n)∪(D n∪J n))∪B n := by
    intro ω hw
    by_cases hA : ω∈A n
    · exact Or.inl (Or.inl (Or.inl hA))
    by_cases hC : ω∈Cbad n
    · exact Or.inl (Or.inl (Or.inr hC))
    by_cases hD : ω∈D n
    · exact Or.inl (Or.inr (Or.inl hD))
    by_cases hB : ω∈B n
    · exact Or.inr hB
    exact Or.inl (Or.inr (Or.inr ⟨hw,fun h ↦ h.elim (fun h ↦ h.elim hA hC) (fun h ↦ h.elim hD hB)⟩))
  exact (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt
    (by simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hAll hBt))

/-- The endpoint and the reciprocal-shape coordinate retain their distinct
rates under either of the two reported-coordinate holds. -/
noncomputable def heldChordError (α : ℝ) (r : ℕ→ℝ) (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) : ℝ×ℝ :=
  (r n*(logChart (m.estimate n ω)).1,
    Real.sqrt (n:ℝ)*((logChart (m.estimate n ω)).2.2-α))

theorem heldChordError_measurable (α : ℝ) (r : ℕ→ℝ) (m : EstimatorSequence Ω Param) (n : ℕ) :
    Measurable (heldChordError α r m n) := by
  unfold heldChordError logChart chart
  have := m.measurable_estimate n
  fun_prop

theorem heldChord_error_transfer {a α : ℝ} (ha : 0<a) (hα : 1<α)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (b : EstimatorSequence Ω ℝ) (hold : Bool) (r : ℕ→ℝ) (hr : ∀ᶠ n in atTop,0≤r n)
    (h : TendstoInMeasure P (fun n ω ↦ mixedNorm (r n) (Real.sqrt n)
      (logChart (m.estimate n ω)-heldChordOracle ha hα s b hold n ω)) atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ heldChordError α r m n ω-
      (r n*b.estimate n ω,heldChordTheta ha hα s hold n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h ε hε)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hr,eventually_gt_atTop (0:ℕ)] with n hrn hn
  apply measure_mono
  intro ω hw
  let q := logChart (m.estimate n ω)
  let H := heldChordOracle ha hα s b hold n ω
  let N := Real.sqrt (n:ℝ)
  have hN : 0<N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let M := mixedNorm (r n) N (q-H)
  have hcoords := mixedNorm_coords (r:=r n) (N:=N) (q-H)
  have hM : 0≤M := (mul_nonneg hrn (abs_nonneg _)).trans hcoords.1
  change ε≤‖M-0‖
  rw [sub_zero,Real.norm_of_nonneg hM]
  apply hw.trans
  unfold heldChordError
  rw [sub_zero,Prod.mk_sub_mk,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
  change max |r n*q.1-r n*b.estimate n ω|
    |N*(q.2.2-α)-heldChordTheta ha hα s hold n ω|≤M
  have he : H.1=b.estimate n ω := heldChordCandidate_fst a α hold _ _
  have hβ : H.2.2=α+N⁻¹*heldChordTheta ha hα s hold n ω :=
    heldChordCandidate_shape a α hold _ _
  rw [← he,← mul_sub,show N*(q.2.2-α)-heldChordTheta ha hα s hold n ω=N*(q.2.2-H.2.2) by
    rw [hβ]; field_simp; ring,abs_mul,abs_mul,abs_of_nonneg hrn,abs_of_pos hN]
  exact max_le hcoords.1 hcoords.2.2

/-- Fractional GEV restricted maximizers in both holds. In the endpoint
chart the Poisson and normal coordinates are independent. -/
theorem heldChord_fractional_joint_limit {a α : ℝ} (ha : 0<a) (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param) (hold : Bool)
    (hm : HeldChordFits (heldChordDomain a α hold) s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (heldChordError α (Edge.scale (coefficient a α) α) m)
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod
        (gaussianReal 0 (1/heldChordInformation a α (heldChordV a α hold)).toNNReal)) := by
  let := poissonLaw_probability α
  obtain ⟨b,hb⟩ := endpointOracle_exists ha hα s
  let r := Edge.scale (coefficient a α) α
  let v := heldChordV a α hold
  have hr := Edge.scale_tendsto (edgeLaw ha (show 0<α by linarith))
  have hbT := boundedInProbability_of_limit (endpoint_oracle_limit ha hα h2 s b hb)
  have ht := heldChord_log_oracle_transfer ha hα h2.le s m hold hm b hb r hr
    (sqrt_div_edge_scale ha hα h2) hbT (heldChord_fractional_edge ha hα s)
  have hj := heldChord_fractional_score_joint ha hα h2 v s b hb
  have hj' : TendstoInDistribution (fun n ω ↦ (r n*b.estimate n ω,heldChordTheta ha hα s hold n ω))
      atTop id (fun _ ↦ P)
      (((poissonLaw α).map (poissonRoot α)).prod
        (gaussianReal 0 (1/heldChordInformation a α v).toNNReal)) := by
    have hh : TendstoInDistribution (fun n ω ↦ (r n*b.estimate n ω,heldChordTheta ha hα s hold n ω))
        atTop id (fun _ ↦ P) (((poissonLaw α).map (poissonRoot α)).prod
          ((multivariateGaussian 0 (information a α)⁻¹).map (heldChordInfluence a α v))) := by
      refine hj.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
      filter_upwards [heldChordSource_score ha hα v s n] with ω hw
      apply Prod.ext
      · rfl
      · change (v*normalizedScore s (nuisanceScore a α) n ω 0+
        normalizedScore s (nuisanceScore a α) n ω 1)/heldChordInformation a α v =
        heldChordTheta ha hα s hold n ω
        unfold heldChordTheta heldChordSourceU
        rw [hw]
    refine ⟨hh.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have Ht := hh.tendsto
    simp only [Measure.map_id] at Ht ⊢
    have hEq : (⟨((poissonLaw α).map (poissonRoot α)).prod
        ((multivariateGaussian 0 (information a α)⁻¹).map (heldChordInfluence a α v)),
        inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
      ⟨((poissonLaw α).map (poissonRoot α)).prod
        (gaussianReal 0 (1/heldChordInformation a α v).toNNReal),inferInstance⟩ :=
      Subtype.ext (congrArg (fun μ : Measure ℝ ↦ ((poissonLaw α).map (poissonRoot α)).prod μ)
        (heldChordInfluence_law ha hα v))
    rw [hEq] at Ht
    exact Ht

  exact limit_of_sub_tendstoInMeasure hj' (fun n ↦ (heldChordError_measurable α r m n).aemeasurable)
    (heldChord_error_transfer ha hα s m b hold r (hr.eventually (eventually_ge_atTop 0)) ht)

/-- Critical GEV restricted maximizers under either hold. The physical
endpoint error has variance a²; the reciprocal-shape coordinate has
the inverse scalar restricted information. -/
theorem heldChord_critical_joint_limit {a : ℝ} (ha : 0<a)
    (s : IIDSample P (distanceLaw a 2)) (m : EstimatorSequence Ω Param) (hold : Bool)
    (hm : HeldChordFits (heldChordDomain a 2 hold) s m) :
    TendstoInDistribution (heldChordError 2 criticalRate m) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod
        (gaussianReal 0 (1/heldChordInformation a 2 (heldChordV a 2 hold)).toNNReal)) := by
  have hα : (1:ℝ)<2 := by norm_num
  obtain ⟨b,hb⟩ := endpointOracle_exists ha hα s
  let v := heldChordV a 2 hold
  have hbT := boundedInProbability_of_limit (critical_endpoint_oracle_limit ha s b hb)
  have ht := heldChord_log_oracle_transfer ha hα le_rfl s m hold hm b hb criticalRate criticalRate_atTop
    GPDJoint.critical_sqrt_ratio hbT (heldChord_critical_edge ha s)
  have hj := heldChord_critical_score_joint ha v s
  have hj' : TendstoInDistribution (fun n ω ↦
      (Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/coefficient a 2,
        heldChordTheta ha hα s hold n ω)) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (gaussianReal 0 (1/heldChordInformation a 2 v).toNNReal)) := by
    have hh : TendstoInDistribution (fun n ω ↦
        (Edge.score (distanceLaw a 2) 2 (criticalRate n) n (fun i ↦ s.obs i ω) 0/coefficient a 2,
          heldChordTheta ha hα s hold n ω)) atTop id (fun _ ↦ P)
        ((gaussianReal 0 (a^2).toNNReal).prod
          ((multivariateGaussian 0 (information a 2)⁻¹).map (heldChordInfluence a 2 v))) := by
      refine hj.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
      filter_upwards [heldChordSource_score ha hα v s n] with ω hw
      apply Prod.ext
      · rfl
      · change (v*normalizedScore s (nuisanceScore a 2) n ω 0+
        normalizedScore s (nuisanceScore a 2) n ω 1)/heldChordInformation a 2 v =
        heldChordTheta ha hα s hold n ω
        unfold heldChordTheta heldChordSourceU
        rw [hw]
    refine ⟨hh.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have Ht := hh.tendsto
    simp only [Measure.map_id] at Ht ⊢
    have hEq : (⟨(gaussianReal 0 (a^2).toNNReal).prod
        ((multivariateGaussian 0 (information a 2)⁻¹).map (heldChordInfluence a 2 v)),
        inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
      ⟨(gaussianReal 0 (a^2).toNNReal).prod
        (gaussianReal 0 (1/heldChordInformation a 2 v).toNNReal),inferInstance⟩ :=
      Subtype.ext (congrArg (fun μ : Measure ℝ ↦ (gaussianReal 0 (a^2).toNNReal).prod μ)
        (heldChordInfluence_law ha hα v))
    rw [hEq] at Ht
    exact Ht

  have hj'' : TendstoInDistribution (fun n ω ↦
      (criticalRate n*b.estimate n ω,heldChordTheta ha hα s hold n ω))
      atTop id (fun _ ↦ P)
      ((gaussianReal 0 (a^2).toNNReal).prod (gaussianReal 0 (1/heldChordInformation a 2 v).toNNReal)) := by
    apply limit_of_sub_tendstoInMeasure hj'
      (fun n ↦ ((b.measurable_estimate n).const_mul _).aemeasurable.prodMk (hj'.forall_aemeasurable n).snd)
    have he := critical_endpoint_oracle_linearization ha s b hb
    rw [tendstoInMeasure_iff_norm] at he ⊢
    intro ε hε
    apply (he ε hε).congr
    intro n
    congr 1
    ext ω
    simp only [Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,le_max_iff,
      Set.mem_ofPred_eq,not_le.mpr hε,or_false]
  exact limit_of_sub_tendstoInMeasure hj'' (fun n ↦ (heldChordError_measurable 2 criticalRate m n).aemeasurable)
    (heldChord_error_transfer ha hα s m b hold criticalRate
      (criticalRate_atTop.eventually (eventually_ge_atTop 0)) ht)

end Asymptotics.Endpoint.GEV
end
