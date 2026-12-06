module
public import Asymptotics.Families.HalfHeldPositivePath
public import Asymptotics.Families.Twopiece3UniformCounts

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfHeldPositiveApprox
open HalfHeldPositiveUnique (K mark)
open HalfHeldGlobalConfine HalfHeldCrossingRate SgedHalfFaceExperiment
open SgedHalfHeldChart (leftWidth join)
open HalfFacePathLaw (markPath)
open Twopiece3UniformCounts (count count_nonneg count_moments)

noncomputable def loss (v : ℝ) (z : ℝ×ℝ×ℝ) := (max (z.1-z.2.2) 0/z.2.1)^v

theorem loss_uniform {v b j ε : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (he : 0<ε) :
    ∃ δ>0,∀ j' a' z : ℝ,|j'-j|<δ→|a'-b|<δ→0≤z→
      |loss v (j',a',z)-loss v (j,b,z)|≤ε := by
  let S := Icc (j-1) (j+1) ×ˢ (Icc (b/2) (b+1) ×ˢ Icc 0 (j+1))
  have hS : IsCompact S := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  have hden (z : ℝ×ℝ×ℝ) (hz : z∈S) : z.2.1≠0 := ne_of_gt ((_root_.half_pos hb).trans_le hz.2.1.1)
  have hc : ContinuousOn (loss v) S := by
    unfold loss
    exact (((continuous_fst.sub continuous_snd.snd).max continuous_const).continuousOn.div
      continuous_snd.fst.continuousOn hden).rpow_const
      (fun _ _ ↦ Or.inr hv.le)
  obtain ⟨δ,hδ,hδ'⟩ := Metric.uniformContinuousOn_iff.mp (hS.uniformContinuousOn_of_continuous hc) ε he
  let e := min δ (min 1 (b/2))
  refine ⟨e,by unfold e; positivity,fun j' a' z hj' ha' hz ↦ ?_⟩
  have hj1 := hj'.trans_le ((min_le_right _ _).trans (min_le_left _ _))
  have ha1 := ha'.trans_le ((min_le_right _ _).trans (min_le_left _ _))
  have ha2 := ha'.trans_le ((min_le_right _ _).trans (min_le_right _ _))
  by_cases h : z≤j+1
  · have hx : (j',a',z)∈S := by
      exact ⟨⟨by linarith [(abs_lt.mp hj1).1],by linarith [(abs_lt.mp hj1).2]⟩,
        ⟨by linarith [(abs_lt.mp ha2).1],by linarith [(abs_lt.mp ha1).2]⟩,⟨hz,h⟩⟩
    have hy : (j,b,z)∈S := ⟨⟨by linarith,by linarith⟩,⟨by linarith,by linarith⟩,⟨hz,h⟩⟩
    have hd : dist (j',a',z) (j,b,z)<δ := by
      simp only [Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_self,abs_zero]
      exact ⟨hj'.trans_le (min_le_left _ _),ha'.trans_le (min_le_left _ _),hδ⟩
    exact (by simpa [Real.dist_eq] using hδ' _ hx _ hy hd : |loss v (j',a',z)-loss v (j,b,z)|<ε).le
  · have hj0 : j'≤j+1 := by linarith [(abs_lt.mp hj1).2]
    have hjz : j'≤z := hj0.trans (le_of_not_ge h)
    have hjz' : j≤z := by linarith
    simp [loss,max_eq_right (sub_nonpos.mpr hjz),max_eq_right (sub_nonpos.mpr hjz'),zero_rpow hv.ne',he.le]

theorem mark_eval {v b j R x : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j)
    (hx : 0<x) (k : K) (hk : 0<R*(k:ℝ)) :
    mark hv hb hj R x k=loss v (j,b,x/(R*(k:ℝ))) := by
  simp only [mark,dif_pos hx,ContinuousMap.coe_mk,loss]
  by_cases h : x≤j*(R*(k:ℝ))
  · have hd : x/(2*j)≤R*(k:ℝ) := (div_le_iff₀ (mul_pos two_pos hj)).mpr (by nlinarith)
    rw [max_eq_left hd,max_eq_left (sub_nonneg.mpr h),
      max_eq_left (sub_nonneg.mpr ((div_le_iff₀ hk).mpr h))]
    congr 1
    have hne := mul_ne_zero_iff.mp hk.ne'
    field_simp [hb.ne',hne.1,hne.2]
    <;> ring
  · have h' : j≤x/(R*(k:ℝ)) := (le_div_iff₀ hk).mpr (le_of_not_ge h)
    rw [max_eq_right (sub_nonpos.mpr (le_of_not_ge h)),max_eq_right (sub_nonpos.mpr h'),zero_div,zero_div]

theorem mark_nonpositive {v b j R x : ℝ} (hv : 0<v) (hb : 0<b) (hj : 0<j) (hx : 0<x)
    (k : K) (hk : R*(k:ℝ)≤0) : mark hv hb hj R x k=0 := by
  have h : j*(R*(k:ℝ))≤0 := mul_nonpos_of_nonneg_of_nonpos hj.le hk
  simp [mark,hx,max_eq_right (by linarith : j*(R*(k:ℝ))-x≤0),zero_rpow hv.ne']

theorem crossing_eval {v b x w : ℝ} (hv : 0<v) (hb : 0<b) (hw : w∈Ioo (0:ℝ) 1) :
    crossing v b x w=loss v
      (join (μ v b) v (σ v b) w/w,leftWidth v (σ v b) w/w,x/w) := by
  have ha : 0<leftWidth v (σ v b) w := (chart_mem hv hb hw).2.1
  unfold crossing loss
  rw [← sub_div,div_eq_mul_inv (join (μ v b) v (σ v b) w-x)]
  have hh := max_mul_of_nonneg (join (μ v b) v (σ v b) w-x) 0 (inv_nonneg.mpr hw.1.le)
  rw [zero_mul] at hh
  rw [← hh]
  congr 1
  field_simp [ha.ne',hw.1.ne']

theorem crossing_local {v b ε : ℝ} (hv : 0<v) (hb : 0<b) (he : 0<ε) :
    ∃ δ>0,δ≤1 ∧ ∀ w∈Ioo (0:ℝ) δ,∀ x>0,
      |crossing v b x w-loss v (jPrime v b,b,x/w)|≤ε ∧
      ((jPrime v b+1)*w<x→crossing v b x w=0) := by
  have hj : 0<jPrime v b := mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)
  obtain ⟨e,he',hbound⟩ := loss_uniform hv hb hj he
  have hJ0 : join (μ v b) v (σ v b) 0=0 :=
    congrArg (fun q : SgedKernel.Parameter ↦ q.2.1) (chart_zero hv hb)
  have hA0 : leftWidth v (σ v b) 0=0 :=
    congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.1) (chart_zero hv hb)
  have hJ : Tendsto (fun w ↦ join (μ v b) v (σ v b) w/w) (𝓝[>] (0:ℝ)) (𝓝 (jPrime v b)) := by
    simpa [hJ0,smul_eq_mul,div_eq_mul_inv,mul_comm] using (join_derivative hv hb).tendsto_slope_zero_right
  have hA : Tendsto (fun w ↦ leftWidth v (σ v b) w/w) (𝓝[>] (0:ℝ)) (𝓝 b) := by
    simpa [hA0,smul_eq_mul,div_eq_mul_inv,mul_comm] using (left_derivative hv hb).tendsto_slope_zero_right
  have hnear : ∀ᶠ w in 𝓝[>] (0:ℝ),
      |join (μ v b) v (σ v b) w/w-jPrime v b|<e ∧
      |leftWidth v (σ v b) w/w-b|<e ∧ join (μ v b) v (σ v b) w/w<jPrime v b+1 := by
    filter_upwards [Metric.tendsto_nhds.mp hJ e he',Metric.tendsto_nhds.mp hA e he',
      hJ.eventually (Iio_mem_nhds (lt_add_one (jPrime v b)))] with w hw ha hj
    exact ⟨by simpa [Real.dist_eq] using hw,by simpa [Real.dist_eq] using ha,hj⟩
  obtain ⟨d,hd,hd'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  refine ⟨min d 1,lt_min hd one_pos,min_le_right _ _,fun w hw x hx ↦ ?_⟩
  have hw' : w∈Ioo (0:ℝ) 1 := ⟨hw.1,hw.2.trans_le (min_le_right _ _)⟩
  have h := hd' ⟨hw.1,hw.2.trans_le (min_le_left _ _)⟩
  constructor
  · rw [crossing_eval hv hb hw']
    exact hbound _ _ _ h.1 h.2.1 (div_nonneg hx.le hw.1.le)
  · intro hcut
    have hJ' := (div_lt_iff₀ hw.1).mp h.2.2
    unfold crossing
    rw [max_eq_right (sub_nonpos.mpr ((hJ'.trans hcut).le)),zero_div,zero_rpow hv.ne']

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem crossing_window {v b R ε : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R) (he : 0<ε)
    (s : IIDSample P (halfLaw v b)) (B : ℝ) (hB : 0<B) :
    ∀ᶠ n : ℕ in atTop,∀ ω, (∀ i,0<s.obs i ω)→
      count s n (Iic ((jPrime v b+1)*R/(n:ℝ))) ω≤B→∀ k : K,0≤(k:ℝ)→
        |(∑ i∈Finset.range n,crossing v b (s.obs i ω) (R*(k:ℝ)/(n:ℝ)))-
          markPath s (mark hv hb (mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)) R) n ω k|≤ε := by
  have hj : 0<jPrime v b := mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)
  obtain ⟨δ,hδ,hδ1,hclose⟩ := crossing_local hv hb (ε:=ε/B) (div_pos he hB)
  have hN : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hN.eventually (eventually_gt_atTop (R/δ))] with n hn hnδ
  intro ω hx hcount k hk
  let w := R*(k:ℝ)/(n:ℝ)
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hk1 : (k:ℝ)≤1 := by
    have h := k.prop
    rw [mem_closedBall,Real.dist_eq,sub_zero,abs_of_nonneg hk] at h
    exact h
  have hw : 0≤w := div_nonneg (mul_nonneg hR.le hk) hn0.le
  have hwδ : w<δ := by
    apply (div_lt_iff₀ hn0).mpr
    have h := (div_lt_iff₀ hδ).mp hnδ
    linarith [mul_le_of_le_one_right hR.le hk1]
  have hmark : markPath s (mark hv hb hj R) n ω k=
      ∑ i∈Finset.range n,mark hv hb hj R ((n:ℝ)*s.obs i ω) k := by
    unfold markPath
    rw [ContinuousMap.sum_apply]
    exact Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ mark hv hb hj R ((n:ℝ)*s.obs i ω) k) n
  change |(∑ i∈Finset.range n,crossing v b (s.obs i ω) w)-markPath s (mark hv hb hj R) n ω k|≤ε
  rw [hmark,← Finset.sum_sub_distrib]
  by_cases hw0 : w=0
  · have hk0 : R*(k:ℝ)=0 := (div_eq_zero_iff.mp hw0).resolve_right hn0.ne'
    change |∑ i∈Finset.range n,(crossing v b (s.obs i ω) w-mark hv hb hj R ((n:ℝ)*s.obs i ω) k)|≤ε
    rw [hw0]
    have ha : leftWidth v (σ v b) 0=0 :=
      congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.1) (chart_zero hv hb)
    simp [crossing,ha,zero_rpow hv.ne',mark_nonpositive hv hb hj (mul_pos hn0 (hx _)) k hk0.le,he.le]
  · have hw0' : 0<w := lt_of_le_of_ne hw (Ne.symm hw0)
    have hkpos : 0<R*(k:ℝ) := (div_pos_iff.mp hw0').elim (fun h ↦ h.1) (fun h ↦ by linarith)
    have hpoint (i : ℕ) :
        |crossing v b (s.obs i ω) w-mark hv hb hj R ((n:ℝ)*s.obs i ω) k|≤
          (ε/B)*(Iic ((jPrime v b+1)*R/(n:ℝ))).indicator (fun _ ↦ (1:ℝ)) (s.obs i ω) := by
      by_cases hi : s.obs i ω∈Iic ((jPrime v b+1)*R/(n:ℝ))
      · rw [indicator_of_mem hi,mul_one,mark_eval hv hb hj (mul_pos hn0 (hx i)) k hkpos]
        have heq : (n:ℝ)*s.obs i ω/(R*(k:ℝ))=s.obs i ω/w := by
          unfold w
          field_simp [hn0.ne',hkpos.ne']
        rw [heq]
        exact (hclose w ⟨hw0',hwδ⟩ (s.obs i ω) (hx i)).1
      · have hi' : (jPrime v b+1)*w<s.obs i ω := by
          have hnot : ¬s.obs i ω≤(jPrime v b+1)*R/(n:ℝ) := hi
          have h := not_le.mp hnot
          have hh : w≤R/(n:ℝ) := div_le_div_of_nonneg_right (mul_le_of_le_one_right hR.le hk1) hn0.le
          have hmul := mul_le_mul_of_nonneg_left hh (show 0≤jPrime v b+1 by linarith)
          have hmul' : (jPrime v b+1)*w≤(jPrime v b+1)*R/(n:ℝ) := by simpa [mul_div_assoc] using hmul
          exact hmul'.trans_lt h
        have hz := (hclose w ⟨hw0',hwδ⟩ (s.obs i ω) (hx i)).2 hi'
        have hxj : jPrime v b*R<(n:ℝ)*s.obs i ω := by
          have hnot : ¬s.obs i ω≤(jPrime v b+1)*R/(n:ℝ) := hi
          have hh := (div_lt_iff₀ hn0).mp (not_le.mp hnot)
          linarith
        rw [hz,HalfHeldPositivePath.cutoff_zero hv hb hj hR hxj,ContinuousMap.zero_apply,sub_self,abs_zero,indicator_of_notMem hi,mul_zero]
    have hsum := (Finset.abs_sum_le_sum_abs (s:=Finset.range n) (f:=fun i ↦
      crossing v b (s.obs i ω) w-mark hv hb hj R ((n:ℝ)*s.obs i ω) k)).trans
      (Finset.sum_le_sum fun i _ ↦ hpoint i)
    rw [← Finset.mul_sum] at hsum
    exact hsum.trans (by
      have h := mul_le_mul_of_nonneg_left hcount (div_nonneg he.le hB.le)
      rwa [div_mul_cancel₀ _ hB.ne'] at h)

theorem count_tight {v b D : ℝ} (hv : 0<v) (hb : 0<b) (hD : 0<D)
    (s : IIDSample P (halfLaw v b)) :
    BoundedInProbability P (fun n ω ↦ count s n (Iic (D/(n:ℝ))) ω) := by
  let _ := half_probability hv hb
  have hp : Continuous (halfDensity v b) := by unfold halfDensity; fun_prop (disch := exact hv.le)
  have he : halfDensity v b 0=peak v b := by simp [halfDensity,zero_rpow hv.ne']
  have edge : Edge.EdgeLaw (halfLaw v b) (peak v b) 1 := by
    rw [← he]
    exact Twopiece2PoissonWindows.half_density_edge hp (halfDensity_nonneg hv hb) (by rw [he]; exact peak_pos hv hb) _ rfl
  have ht : Tendsto (fun n : ℕ ↦ D/(n:ℝ)) atTop (𝓝[>] (0:ℝ)) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_,?_⟩
    · simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul D
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact div_pos hD (Nat.cast_pos.mpr hn)
  have hmass : Tendsto (fun n : ℕ ↦ (n:ℝ)*(halfLaw v b).real (Iic (D/(n:ℝ)))) atTop (𝓝 (peak v b*D)) := by
    have h := (edge.tail.comp ht).mul_const D
    simp only [rpow_one] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    change (halfLaw v b).real (Iic (D/(n:ℝ)))/(D/(n:ℝ))*D=(n:ℝ)*(halfLaw v b).real (Iic (D/(n:ℝ)))
    field_simp [hD.ne',Nat.cast_ne_zero.mpr hn.ne']
  let C := peak v b*D+1
  have hC : 0<C := by unfold C; positivity [peak_pos hv hb]
  intro η hη
  obtain ⟨B,hB,hBt⟩ : ∃ B>0,ENNReal.ofReal (C/B)<η := by
    have H : Tendsto (fun x : ℝ ↦ ENNReal.ofReal (C/x)) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv,Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp
        (tendsto_inv_atTop_zero.const_mul C)
    exact ((eventually_gt_atTop (0:ℝ)).and (H.eventually (Iio_mem_nhds hη))).exists
  refine ⟨B,hB.le,?_⟩
  filter_upwards [hmass.eventually (Iio_mem_nhds (show peak v b*D<C by unfold C; linarith))] with n hn
  let X := count s n (Iic (D/(n:ℝ)))
  obtain ⟨hm,hmean,_⟩ := count_moments s n (measurableSet_Iic (a:=D/(n:ℝ)))
  have hX : ∀ ω,0≤X ω := fun ω ↦ count_nonneg s n _ ω
  have hlin : (∫⁻ ω,ENNReal.ofReal (X ω) ∂P)=ENNReal.ofReal (∫ ω,X ω ∂P) :=
    (ofReal_integral_eq_lintegral_ofReal (hm.integrable (by norm_num)) (ae_of_all _ hX)).symm
  have hsub : {ω | B<‖X ω‖}⊆{ω | ENNReal.ofReal B≤ENNReal.ofReal (X ω)} := by
    intro ω hw
    change B<‖X ω‖ at hw
    rw [Real.norm_of_nonneg (hX ω)] at hw
    exact ENNReal.ofReal_le_ofReal hw.le
  have h := meas_ge_le_lintegral_div hm.aemeasurable.ennreal_ofReal (ENNReal.ofReal_pos.mpr hB).ne' ENNReal.ofReal_ne_top
  apply ((measure_mono hsub).trans h).trans_lt
  rw [hlin,hmean,← ENNReal.ofReal_div_of_pos hB]
  exact (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right hn.le hB.le)).trans_lt hBt

noncomputable def approxCriterion {v b R : ℝ} (hv : 0<v) (hb : 0<b) (s : IIDSample P (halfLaw v b))
    (n : ℕ) (ω : Ω) : C(K,ℝ) :=
  ⟨fun k ↦ (jPrime v b*peak v b-1)*(R*(k:ℝ))-
      markPath s (mark hv hb (mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)) R) n ω k,
    (continuous_subtype_val.const_mul R |>.const_mul _).sub (markPath s (mark hv hb (mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)) R) n ω).continuous⟩

noncomputable def actualCriterion {v b : ℝ} (R : ℝ) (s : IIDSample P (halfLaw v b))
    (n : ℕ) (ω : Ω) (k : K) :=
  ∑ i∈Finset.range n,log (ratio v b (s.obs i ω) (R*(k:ℝ)/(n:ℝ)))

/-- Uniform approximation of the actual, globally held likelihood by
the linear-drift crossing path, down to zero leakage. -/
theorem actual_uniform_error {v b R ε : ℝ} (hv : 0<v) (hb : 0<b) (hR : 0<R) (he : 0<ε)
    (s : IIDSample P (halfLaw v b)) :
    Tendsto (fun n ↦ P {ω | ∃ k : K,0≤(k:ℝ) ∧
      ε < |actualCriterion R s n ω k-approxCriterion (R:=R) hv hb s n ω k|}) atTop (𝓝 0) := by
  let _ := half_probability hv hb
  let D := (jPrime v b+1)*R
  have hD : 0<D := by unfold D; positivity [show 0<jPrime v b from mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)]
  have ht := count_tight hv hb hD s
  have hS := HalfHeldSurvivorUniform.survivor_window hv hb hR (_root_.half_pos he) s
  have hobs : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := half_support (v:=v) (b:=b)
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hE : P {ω | ¬∀ i,0<s.obs i ω}=0 := ae_iff.mp hobs
  apply tendsto_order.2
  refine ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he0 : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B₀,hB₀,hBt⟩ := ht e he0
  let B := B₀+1
  have hB : 0<B := by unfold B; linarith
  have hcross := crossing_window hv hb hR (_root_.half_pos he) s B hB
  have hN : Tendsto (fun n : ℕ ↦ (n:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop
  filter_upwards [eventually_gt_atTop (0:ℕ),hN.eventually (eventually_gt_atTop R),hBt,hcross,hS.eventually (Iio_mem_nhds he0)] with n hn hnR ht' hc hs
  let A := {ω | ∃ w∈Icc (0:ℝ) 1,(n:ℝ)*w≤R ∧
      ε/2 < |(∑ i∈Finset.range n,survivor v b (s.obs i ω) w)-
        (jPrime v b*peak v b-1)*((n:ℝ)*w)|}
  let T := {ω | B₀<‖count s n (Iic (D/(n:ℝ))) ω‖}
  let E := {ω | ¬∀ i,0<s.obs i ω}
  have hsub : {ω | ∃ k : K,0≤(k:ℝ) ∧
      ε < |actualCriterion R s n ω k-approxCriterion (R:=R) hv hb s n ω k|}⊆(A∪T)∪E := by
    intro ω hω
    by_contra! hbad
    simp only [mem_union,not_or,A,T,E,mem_setOf_eq,not_not] at hbad
    obtain ⟨⟨hS,hT⟩,hx⟩ := hbad
    obtain ⟨k,hk,herr⟩ := hω
    let w := R*(k:ℝ)/(n:ℝ)
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hk1 : (k:ℝ)≤1 := by
      have h := k.prop
      rw [mem_closedBall,Real.dist_eq,sub_zero,abs_of_nonneg hk] at h
      exact h
    have hw : 0≤w := div_nonneg (mul_nonneg hR.le hk) hn0.le
    have hw1 : w<1 := (div_lt_one hn0).mpr ((mul_le_of_le_one_right hR.le hk1).trans_lt hnR)
    have heq : (n:ℝ)*w=R*(k:ℝ) := by unfold w; field_simp
    have hwn : (n:ℝ)*w≤R := by rw [heq]; exact mul_le_of_le_one_right hR.le hk1
    have hS' : |(∑ i∈Finset.range n,survivor v b (s.obs i ω) w)-(jPrime v b*peak v b-1)*((n:ℝ)*w)|≤ε/2 := by
      by_contra! hh
      exact hS ⟨w,⟨hw,hw1.le⟩,hwn,hh⟩
    have hcount : count s n (Iic (D/(n:ℝ))) ω≤B := by
      have hh := (not_lt.mp hT : ‖count s n (Iic (D/(n:ℝ))) ω‖≤B₀)
      rw [Real.norm_of_nonneg (count_nonneg s n _ ω)] at hh
      unfold B
      linarith
    have hC := hc ω hx hcount k hk
    have hlog : actualCriterion R s n ω k=∑ i∈Finset.range n,(survivor v b (s.obs i ω) w-crossing v b (s.obs i ω) w) := by
      unfold actualCriterion
      apply Finset.sum_congr rfl
      intro i hi
      by_cases hw0 : w=0
      · change log (ratio v b (s.obs i ω) w)=_
        rw [hw0,ratio,if_pos rfl,log_one,survivor_zero hv hb (hx i).le]
        have ha : leftWidth v (σ v b) 0=0 := congrArg (fun q : SgedKernel.Parameter ↦ q.2.2.1) (chart_zero hv hb)
        simp [crossing,ha,zero_rpow hv.ne']
      · exact log_ratio_eq hv hb ⟨lt_of_le_of_ne hw (Ne.symm hw0),hw1⟩
    rw [hlog,Finset.sum_sub_distrib] at herr
    change ε < |((∑ i∈Finset.range n,survivor v b (s.obs i ω) w)-∑ i∈Finset.range n,crossing v b (s.obs i ω) w)-
      ((jPrime v b*peak v b-1)*(R*(k:ℝ))-markPath s (mark hv hb (mul_pos hb (HalfFaceHeldGeometry.slope_pos hv)) R) n ω k)| at herr
    rw [← heq] at herr
    rw [abs_le] at hS' hC
    rw [lt_abs] at herr
    rcases herr with h|h <;> linarith only [h,hS'.1,hS'.2,hC.1,hC.2]
  have hE' : P E=0 := hE
  have hu : P {ω | ∃ k : K,0≤(k:ℝ) ∧
      ε < |actualCriterion R s n ω k-approxCriterion (R:=R) hv hb s n ω k|}≤P A+P T := by
    apply (measure_mono hsub).trans
    exact ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)).trans_eq (by rw [hE',add_zero])
  exact hu.trans_lt ((ENNReal.add_lt_add hs ht').trans_le (by
    change min η 1/2+min η 1/2≤η
    rw [ENNReal.add_halves]
    exact min_le_left _ _))

end Sample
#print axioms actual_uniform_error
#print axioms count_tight
#print axioms crossing_window
end Asymptotics.HalfHeldPositiveApprox
end
