module

public import Asymptotics.Families.TrGammaHeldLayerRate
public import Asymptotics.Families.PowerLayerWidthBounds
public import Asymptotics.Families.InverseBurrPowerSupport
public import Asymptotics.Families.GenGammaHeldLayerLimit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TrGammaHeldLayerTight

noncomputable def criterion (d : ℝ) (p : ℝ×ℝ) :=
    TrGammaHeldLayerRate.logDensity d p.1 p.2

def domain : Set (ℝ×ℝ) := Ioi 0 ×ˢ Ioi 0

theorem sharp_path {A d : ℝ} (hA : 0<A) (hd : 0<d) :
    Tendsto (fun k : ℝ ↦ TrGammaHeldLayerRate.logDensity d A k) (𝓝[>] 0)
      (𝓝 (log A-A*d)) := by
  have hN : Tendsto GammaPowerLayer.normalizer (𝓝[>] 0) (𝓝 0) := by
    have h := GammaPowerLayer.normalizer_deriv.continuousAt.tendsto.mono_left
      (nhdsWithin_le_nhds (s:=Ioi (0:ℝ)))
    simpa [GammaPowerLayer.normalizer,Gamma_one] using h
  have he := tendsto_exp_neg_atTop_nhds_zero.comp
    (tendsto_inv_nhdsGT_zero.const_mul_atTop (mul_pos hA hd))
  have hE : Tendsto (fun k : ℝ ↦ exp (-A*d/k)) (𝓝[>] 0) (𝓝 0) :=
    he.congr (fun k ↦ by simp only [Function.comp_def]; congr 1; ring)
  simpa [TrGammaHeldLayerRate.logDensity] using
    (hN.const_add (log A-A*d)).sub hE

theorem dominates_sharp {n : ℕ} (d : Fin n → ℝ) (hd : ∀ i,0<d i)
    {p : ℝ×ℝ} (hfit : IsMaxOn (fun p ↦ ∑ i,criterion (d i) p) domain p)
    {A : ℝ} (hA : 0<A) : (∑ i, (log A-A*d i))≤∑ i,criterion (d i) p := by
  have h := tendsto_finsetSum Finset.univ (fun i _ ↦ sharp_path hA (hd i))
  apply le_of_tendsto h
  filter_upwards [self_mem_nhdsWithin] with k (hk:0<k)
  exact hfit (show (A,k)∈domain from ⟨hA,hk⟩)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Tightness of n times the physical smoothing width for actual global
held-scale transformed-gamma maxima at the power truth. -/
theorem width_rate {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : MaximizesInProbability s criterion domain m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*((m.estimate n ω).2/(m.estimate n ω).1)) := by
  let := isProbabilityMeasure_expMeasure ha
  obtain ⟨r,hr,hsmall⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp TrGammaHeldLayerRate.normalizer_small
  change 0<r at hr
  let ε := min (a/10) (min r (1/40))
  have hε : 0<ε := lt_min (by positivity) (lt_min hr (by norm_num))
  obtain ⟨G,hG,hnear⟩ := TrGammaHeldLayerRate.held_competitors_near ha s ε hε
  let F (n : ℕ) : Set Ω := {ω | m.estimate n ω∈domain ∧
    IsMaxOn (sampleLogLikelihood s criterion n ω) domain (m.estimate n ω)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  let E : Set Ω := {ω | ∀ i : ℕ,0<s.obs i ω}
  have hE : P Eᶜ=0 := by
    have hz : (expMeasure a) (Iic (0:ℝ))=0 := by
      rw [← ofReal_cdf,cdf_expMeasure_eq ha]; simp
    have hpos : ∀ᵐ d ∂expMeasure a,0<d := by
      rw [ae_iff]
      simpa only [not_lt,← Set.Iic_def] using hz
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d)) |>.mpr hpos
  let H (n : ℕ) : Set Ω := G n∩F n∩E
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hG.add hF) (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    unfold H
    rw [compl_inter,compl_inter]
    calc
      _≤P ((G n)ᶜ∪(F n)ᶜ)+P Eᶜ := measure_union_le _ _
      _≤P (G n)ᶜ+P (F n)ᶜ := by rw [hE,add_zero]; exact measure_union_le _ _
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hR : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (8400/(a*M))) atTop (𝓝 0) := by
    have ht : Tendsto (fun M : ℝ ↦ 8400/(a*M)) atTop (𝓝 0) := by
      refine (show Tendsto (fun M : ℝ ↦ 8400/a*M⁻¹) atTop (𝓝 0) from by
        simpa using tendsto_inv_atTop_zero.const_mul (8400/a)).congr (fun M ↦ by ring)
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp
      (show Tendsto (fun M : ℝ ↦ 8400/(a*M)) atTop (𝓝 0) from by simpa using ht)
  obtain ⟨M,hMp,hM⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (hR.eventually (Iio_mem_nhds hη2))).exists
  refine ⟨M,hMp.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hH.eventually (Iio_mem_nhds hη2)] with n hn hHn
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let Bad : Set Ω := {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤1/20 ∧
    PowerLayerWidthBounds.layerSum s n w ω<(5/6)*(n:ℝ)*a*w}
  have hsub : {ω | M<‖(n:ℝ)*((m.estimate n ω).2/(m.estimate n ω).1)‖} ⊆ (H n)ᶜ∪Bad := by
    intro ω hω
    by_cases hωH : ω∈H n
    · right
      let A := (m.estimate n ω).1
      let k := (m.estimate n ω).2
      have hp : (m.estimate n ω)∈domain := hωH.1.2.1
      have hA : 0<A := hp.1
      have hk : 0<k := hp.2
      let d : Fin n → ℝ := fun i ↦ s.obs i ω
      have hd (i : Fin n) : 0<d i := hωH.2 i
      have hfit : IsMaxOn (fun p ↦ ∑ i,criterion (d i) p) domain (m.estimate n ω) := by
        intro q hq
        have h := hωH.1.2.2 hq
        simpa only [sampleLogLikelihood_eq_fin,finLogLikelihood,d] using h
      have htrue := dominates_sharp d hd hfit ha
      have hown := dominates_sharp d hd hfit hA
      have hne := hnear n ω hn hωH.1.1 A k hA hk htrue
      have hAlo : a/2≤A := by
        have he := (abs_lt.mp (hne.1.trans_le (min_le_left _ _))).1
        linarith
      have hAhi : A≤11*a/10 := by
        have he := (abs_lt.mp (hne.1.trans_le (min_le_left _ _))).2
        linarith
      have hkmax : k≤1/40 := hne.2.le.trans ((min_le_right _ _).trans (min_le_right _ _))
      have hkR : k≤r := hne.2.le.trans ((min_le_right _ _).trans (min_le_left _ _))
      have hNorm := hsmall (show k∈Ioc 0 r from ⟨hk,hkR⟩)
      change GammaPowerLayer.normalizer k≤(3/4)*k at hNorm
      let w := k/A
      have hw : 0<w := div_pos hk hA
      have hwmax : a*w≤1/20 := by
        dsimp [w]
        rw [← mul_div_assoc]
        apply (div_le_iff₀ hA).mpr
        nlinarith [mul_le_mul_of_nonneg_left hkmax ha.le]
      have hbig : M/(n:ℝ)≤w := by
        change M<‖(n:ℝ)*w‖ at hω
        rw [Real.norm_eq_abs,abs_of_pos (mul_pos hnR hw)] at hω
        exact (div_le_iff₀ hnR).mpr (by linarith [hω.le])
      have hW : PowerLayerWidthBounds.layerSum s n w ω≤(n:ℝ)*GammaPowerLayer.normalizer k := by
        unfold PowerLayerWidthBounds.layerSum
        rw [← Fin.sum_univ_eq_sum_range]
        change (∑ i : Fin n,PowerLayerWidthBounds.mark w (d i))≤_
        change (∑ i, (log A-A*d i))≤∑ i,TrGammaHeldLayerRate.logDensity (d i) A k at hown
        unfold TrGammaHeldLayerRate.logDensity at hown
        simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
          Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hown
        have he (i : Fin n) : PowerLayerWidthBounds.mark w (d i)=exp (-A*d i/k) := by
          unfold PowerLayerWidthBounds.mark w
          congr 1
          field_simp
        simp_rw [he]
        linarith
      have hkw : k=A*w := by dsimp [w]; field_simp
      have hcmp : (n:ℝ)*GammaPowerLayer.normalizer k<(5/6)*(n:ℝ)*a*w := by
        have h := mul_le_mul_of_nonneg_left hNorm hnR.le
        rw [hkw] at h
        have h' := mul_le_mul_of_nonneg_right hAhi (mul_pos hnR hw).le
        nlinarith [mul_pos (mul_pos hnR ha) hw]
      exact ⟨w,hbig,hwmax,hW.trans_lt hcmp⟩
    · exact Or.inl hωH
  calc
    _≤P ((H n)ᶜ∪Bad) := measure_mono hsub
    _≤P (H n)ᶜ+P Bad := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add hHn
      ((PowerLayerWidthBounds.uniform_lower_failure ha hMp s hn).trans_lt hM)
    _=η := ENNReal.add_halves _

theorem rate_score {n : ℕ} (d : Fin n → ℝ) {A k : ℝ} (hA : 0<A) (hk : 0<k)
    (hfit : IsMaxOn (fun p ↦ ∑ i,criterion (d i) p) domain (A,k)) :
    (n:ℝ)/A-(∑ i,d i)+∑ i,d i/k*exp (-A*d i/k)=0 := by
  have hterm (i : Fin n) : HasDerivAt (fun c ↦ TrGammaHeldLayerRate.logDensity (d i) c k)
      (A⁻¹-d i+d i/k*exp (-A*d i/k)) A := by
    unfold TrGammaHeldLayerRate.logDensity
    have h := (((hasDerivAt_log hA.ne').sub ((hasDerivAt_id A).mul_const (d i))).add_const
      (GammaPowerLayer.normalizer k)).sub
      (((((hasDerivAt_id A).neg).mul_const (d i)).div_const k).exp)
    convert h using 1
    · rfl
    · simp [id_eq,Pi.neg_apply]; ring
  have hder := HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hterm i)
  have hmax : IsMaxOn (fun c : ℝ ↦ ∑ i,TrGammaHeldLayerRate.logDensity (d i) c k) (Ioi 0) A :=
    fun c hc ↦ hfit (show (c,k)∈domain from ⟨hc,hk⟩)
  have hz := (hmax.isLocalMax (Ioi_mem_nhds hA)).hasDerivAt_eq_zero hder
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hz
  simpa [div_eq_mul_inv] using hz

/-- The bulk-rate profile is closer to the sharp exponential rate than
the root-n scale as soon as the contact width is localized. -/
theorem rate_gap_bound {n : ℕ} (hn : 0<n) (d : Fin n → ℝ) (hd : ∀ i,0<d i)
    {A k : ℝ} (hA : 0<A) (hk : 0<k)
    (hfit : IsMaxOn (fun p ↦ ∑ i,criterion (d i) p) domain (A,k)) :
    let A₀ := (n:ℝ)/(∑ i,d i)
    let w := k/A
    0≤A-A₀ ∧ (n:ℝ)*(A-A₀)≤2*A*(∑ i,PowerLayerWidthBounds.mark (2*w) (d i)) := by
  intro A₀ w
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hD : 0<∑ i,d i := Finset.sum_pos (fun i _ ↦ hd i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hA₀ : 0<A₀ := div_pos hnR hD
  let S := ∑ i,d i/k*exp (-A*d i/k)
  have hS : 0≤S := Finset.sum_nonneg (fun i _ ↦ mul_nonneg (div_pos (hd i) hk).le (exp_pos _).le)
  have hscore := rate_score d hA hk hfit
  change (n:ℝ)/A-(∑ i,d i)+S=0 at hscore
  have hInv : (n:ℝ)/A₀=∑ i,d i := by dsimp [A₀]; field_simp
  have hrel : (n:ℝ)*(A-A₀)=A*A₀*S := by
    rw [← hInv] at hscore
    field_simp [hA.ne',hA₀.ne'] at hscore
    nlinarith only [hscore]
  have hgap : 0≤A-A₀ := by
    apply nonneg_of_mul_nonneg_right _ hnR
    rw [hrel]
    positivity
  have hbound (i : Fin n) : d i/k*exp (-A*d i/k)≤
      (2/A)*PowerLayerWidthBounds.mark (2*w) (d i) := by
    let u := A*d i/k
    have hu : 0<u := div_pos (mul_pos hA (hd i)) hk
    have h := mul_le_mul_of_nonneg_right (show u≤2*exp (u/2) by linarith [add_one_le_exp (u/2)])
      (exp_pos (-u)).le
    have he : exp (u/2)*exp (-u)=exp (-u/2) := by rw [← exp_add]; congr 1; ring
    rw [mul_assoc,he] at h
    have hw : 0<w := div_pos hk hA
    unfold PowerLayerWidthBounds.mark
    have h1 : -d i/(2*w)= -u/2 := by dsimp [w,u]; field_simp <;> ring
    have h2 : d i/k=u/A := by dsimp [u]; field_simp
    rw [h1,h2,show -A*d i/k= -u by dsimp [u]; ring]
    have H := div_le_div_of_nonneg_right h hA.le
    convert H using 1 <;> ring
  have hsum := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hbound i)
  rw [← Finset.mul_sum] at hsum
  refine ⟨hgap,?_⟩
  rw [hrel]
  have hmul := mul_le_mul_of_nonneg_left hsum (mul_pos hA hA₀).le
  change A*A₀*S≤_ at hmul
  have hEq : A*A₀*(2/A)=2*A₀ := by field_simp
  rw [← mul_assoc,hEq] at hmul
  exact hmul.trans (mul_le_mul_of_nonneg_right (by linarith)
    (Finset.sum_nonneg fun i _ ↦ (exp_pos _).le))

/-- A bounded layer window has an O(1) expected soft contact count,
so on the root-n scale its bulk-score correction vanishes. -/
theorem scaled_layer_sum_negligible {a M : ℝ} (ha : 0<a) (hM : 0<M)
    (s : IIDSample P (expMeasure a)) :
    TendstoInMeasure P (fun (n:ℕ) ω ↦ (sqrt (n:ℝ))⁻¹*
      PowerLayerWidthBounds.layerSum s n (2*M/(n:ℝ)) ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hLim : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (2*a*M/(ε*sqrt (n:ℝ)))) atTop (𝓝 0) := by
    have hs := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
    have hh : Tendsto (fun n : ℕ ↦ 2*a*M/(ε*sqrt (n:ℝ))) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop (hs.const_mul_atTop hε)
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hLim
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  let w := 2*M/(n:ℝ)
  have hw : 0<w := by dsimp [w]; positivity
  let Z := PowerLayerWidthBounds.layerSum s n w
  obtain ⟨hLp,hmean,hvar⟩ := PowerLayerWidthBounds.sum_moments ha hw s n
  have hZ (ω : Ω) : 0≤Z ω := Finset.sum_nonneg (fun i _ ↦ (exp_pos _).le)
  have hh : 0<ε*sqrt (n:ℝ) := mul_pos hε hs
  have hsub : {ω | ε≤‖(sqrt (n:ℝ))⁻¹*Z ω-0‖}⊆
      {ω | ENNReal.ofReal (ε*sqrt (n:ℝ))≤ENNReal.ofReal (Z ω)} := by
    intro ω hω
    change ε≤‖(sqrt (n:ℝ))⁻¹*Z ω-0‖ at hω
    rw [sub_zero,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (inv_pos.mpr hs).le (hZ ω))] at hω
    apply ENNReal.ofReal_le_ofReal
    have H := mul_le_mul_of_nonneg_right hω hs.le
    rw [show (sqrt (n:ℝ))⁻¹*Z ω*sqrt (n:ℝ)=Z ω by field_simp] at H
    exact H
  refine (measure_mono hsub).trans ((meas_ge_le_lintegral_div hLp.aemeasurable.ennreal_ofReal
    (ENNReal.ofReal_pos.mpr hh).ne' ENNReal.ofReal_ne_top).trans ?_)
  rw [← ofReal_integral_eq_lintegral_ofReal (hLp.integrable one_le_two) (ae_of_all _ hZ),
    ← ENNReal.ofReal_div_of_pos hh,hmean]
  apply ENNReal.ofReal_le_ofReal
  apply div_le_div_of_nonneg_right _ hh.le
  have h0 : a*w/(1+a*w)≤a*w := by
    apply (div_le_iff₀ (by positivity)).mpr
    nlinarith [sq_nonneg (a*w)]
  have h := mul_le_mul_of_nonneg_left h0 hnR.le
  have he : (n:ℝ)*(a*w)=2*a*M := by dsimp [w]; field_simp
  exact h.trans_eq he

/-- The actual fitted shape product has the sharp-face Gaussian limit.
The remaining nonregular coordinate is the smoothing width. -/
theorem bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (hm : MaximizesInProbability s criterion domain m) :
    TendstoInDistribution (rootNError (fun n ω ↦ (m.estimate n ω).1) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  let := isProbabilityMeasure_expMeasure ha
  have hCLT := Threshold.fixed_exponential_rate_limit ha s
  apply limit_of_sub_tendstoInMeasure hCLT
  · intro n
    exact (((measurable_fst.comp (m.measurable_estimate n)).sub_const a).const_smul (sqrt (n:ℝ))).aemeasurable
  have hWidth := width_rate ha s m hm
  obtain ⟨G,hG,hnear⟩ := TrGammaHeldLayerRate.held_competitors_near ha s a ha
  let F (n : ℕ) : Set Ω := {ω | m.estimate n ω∈domain ∧
    IsMaxOn (sampleLogLikelihood s criterion n ω) domain (m.estimate n ω)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  let E : Set Ω := {ω | ∀ i : ℕ,0<s.obs i ω}
  have hE : P Eᶜ=0 := by
    have hz : (expMeasure a) (Iic (0:ℝ))=0 := by
      rw [← ofReal_cdf,cdf_expMeasure_eq ha]; simp
    have hpos : ∀ᵐ d ∂expMeasure a,0<d := by
      rw [ae_iff]
      simpa only [not_lt,← Set.Iic_def] using hz
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d)) |>.mpr hpos
  let H (n : ℕ) := G n∩F n∩E
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hG.add hF) (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    unfold H
    rw [compl_inter,compl_inter]
    calc
      _≤P ((G n)ᶜ∪(F n)ᶜ)+P Eᶜ := measure_union_le _ _
      _≤P (G n)ᶜ+P (F n)ᶜ := by rw [hE,add_zero]; exact measure_union_le _ _
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2 ⟨fun t ht ↦ Eventually.of_forall fun _ ↦ ht.trans_le bot_le,?_⟩
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hWidth (η/3) hη3
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have hSmall := (tendstoInMeasure_iff_norm.mp (scaled_layer_sum_negligible ha hM s))
    (ε/(4*a)) (by positivity)
  filter_upwards [eventually_gt_atTop (0:ℕ), hH.eventually (Iio_mem_nhds hη3),
    hRt,hSmall.eventually (Iio_mem_nhds hη3)] with n hn hHn hRn hSn
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hSqrt : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  let B := {ω | R<‖(n:ℝ)*((m.estimate n ω).2/(m.estimate n ω).1)‖}
  let C := {ω | ε/(4*a)≤‖(sqrt (n:ℝ))⁻¹*PowerLayerWidthBounds.layerSum s n (2*M/n) ω-0‖}
  have hsub : {ω | ε≤‖rootNError (fun n ω ↦ (m.estimate n ω).1) a n ω -
      rootNError (fun n ω ↦ (empiricalMean s id n ω)⁻¹) a n ω -0‖}⊆ (H n)ᶜ∪B∪C := by
    intro ω hω
    by_cases hωH : ω∈H n
    · by_cases hωB : ω∈B
      · exact Or.inl (Or.inr hωB)
      · right
        let A := (m.estimate n ω).1
        let k := (m.estimate n ω).2
        let w := k/A
        have hp : m.estimate n ω∈domain := hωH.1.2.1
        have hA : 0<A := hp.1
        have hk : 0<k := hp.2
        have hw : 0<w := div_pos hk hA
        let d : Fin n → ℝ := fun i ↦ s.obs i ω
        have hd (i : Fin n) : 0<d i := hωH.2 i
        have hfit : IsMaxOn (fun p ↦ ∑ i,criterion (d i) p) domain (A,k) := by
          intro q hq
          have h := hωH.1.2.2 hq
          simpa only [sampleLogLikelihood_eq_fin,finLogLikelihood,d] using h
        have htrue := dominates_sharp d hd hfit ha
        have hne := hnear n ω hn hωH.1.1 A k hA hk htrue
        have hAhi : A≤2*a := by linarith [(abs_lt.mp hne.1).2]
        have hwidth : w≤M/(n:ℝ) := by
          have hnot : ¬ R<‖(n:ℝ)*w‖ := hωB
          rw [Real.norm_eq_abs,abs_of_pos (mul_pos hnR hw)] at hnot
          apply (le_div_iff₀ hnR).mpr
          dsimp [M]
          linarith [le_of_not_gt hnot]
        let A₀ := (empiricalMean s id n ω)⁻¹
        have hEq : A₀=(n:ℝ)/(∑ i,d i) := by
          unfold A₀ empiricalMean
          rw [← Fin.sum_univ_eq_sum_range]
          simp [d,smul_eq_mul,mul_inv,div_eq_mul_inv,mul_comm]
        have hb := rate_gap_bound hn d hd hA hk hfit
        rw [← hEq] at hb
        have hGap : 0≤A-A₀ := hb.1
        have hsum : (∑ i,PowerLayerWidthBounds.mark (2*w) (d i))≤
            PowerLayerWidthBounds.layerSum s n (2*M/n) ω := by
          unfold PowerLayerWidthBounds.layerSum
          rw [← Fin.sum_univ_eq_sum_range]
          apply Finset.sum_le_sum
          intro i _
          apply PowerLayerWidthBounds.mark_mono (by positivity)
          · rw [mul_div_assoc]
            exact mul_le_mul_of_nonneg_left hwidth (by norm_num)
          · exact (hd i).le
        have hUpper : (n:ℝ)*(A-A₀)≤4*a*PowerLayerWidthBounds.layerSum s n (2*M/n) ω := by
          apply hb.2.trans
          exact mul_le_mul (by linarith) hsum
            (Finset.sum_nonneg fun i _ ↦ (exp_pos _).le) (by positivity)
        have hω' : ε≤sqrt (n:ℝ)*(A-A₀) := by
          change ε≤‖sqrt (n:ℝ) • (A-a)-sqrt (n:ℝ) • (A₀-a)-0‖ at hω
          rw [smul_eq_mul,smul_eq_mul,sub_zero,← mul_sub,
            show A-a-(A₀-a)=A-A₀ by ring,Real.norm_eq_abs,
            abs_of_nonneg (mul_nonneg hSqrt.le hGap)] at hω
          exact hω
        have hmult := mul_le_mul_of_nonneg_right hω' hSqrt.le
        have hsq : sqrt (n:ℝ)*(A-A₀)*sqrt (n:ℝ)=(n:ℝ)*(A-A₀) := by
          rw [show sqrt (n:ℝ)*(A-A₀)*sqrt (n:ℝ)=(sqrt (n:ℝ))^2*(A-A₀) by ring,
            sq_sqrt hnR.le]
        rw [hsq] at hmult
        have hlow : ε*sqrt (n:ℝ)≤4*a*PowerLayerWidthBounds.layerSum s n (2*M/n) ω :=
          hmult.trans hUpper
        change ε/(4*a)≤‖(sqrt (n:ℝ))⁻¹*PowerLayerWidthBounds.layerSum s n (2*M/n) ω-0‖
        have hpos : 0≤PowerLayerWidthBounds.layerSum s n (2*M/n) ω :=
          Finset.sum_nonneg (fun i _ ↦ (exp_pos _).le)
        rw [sub_zero,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (inv_pos.mpr hSqrt).le hpos),
          ← div_eq_inv_mul]
        apply (div_le_div_iff₀ (by positivity : 0<4*a) hSqrt).mpr
        simpa [mul_comm] using hlow
    · exact Or.inl (Or.inl hωH)
  calc
    _≤P ((H n)ᶜ∪B∪C) := measure_mono hsub
    _≤P ((H n)ᶜ∪B)+P C := measure_union_le _ _
    _≤P (H n)ᶜ+P B+P C := add_le_add (measure_union_le _ _) le_rfl
    _<η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hHn hRn) hSn
    _=η := by
      rw [← ENNReal.add_div,← ENNReal.add_div,
        show η+η+η=η*(3:ℝ≥0∞) by rw [show (3:ℝ≥0∞)=1+1+1 by norm_num]; simp [mul_add]]
      exact ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)
/-- The two physical held-scale families share the same A,k experiment
after the signed log-distance observation transform. -/
noncomputable def physicalLog (inverse : Bool) (s d : ℝ) (p : TrGamma.Parameter) : ℝ :=
  if inverse then InvTrGamma.logDensity (log s+d) p
  else TrGamma.logDensity (log s-d) p

def physicalDomain (s : ℝ) : Set TrGamma.Parameter := {p∈TrGamma.domain | p 2=s}

def effective (p : TrGamma.Parameter) : ℝ×ℝ := (p 0*p 1,p 0)

noncomputable def physical (s : ℝ) (p : ℝ×ℝ) : TrGamma.Parameter :=
  WithLp.toLp 2 ![p.2,p.1/p.2,s]

theorem physical_mem {s : ℝ} (hs : 0<s) {q : ℝ×ℝ} (hq : q∈domain) :
    physical s q∈physicalDomain s :=
  ⟨⟨hq.2,div_pos hq.1 hq.2,hs⟩,rfl⟩

theorem effective_mem {s : ℝ} {p : TrGamma.Parameter} (hp : p∈physicalDomain s) :
    effective p∈domain := ⟨mul_pos hp.1.1 hp.1.2.1,hp.1.1⟩

theorem effective_physical {s : ℝ} {q : ℝ×ℝ} (hq : q∈domain) :
    effective (physical s q)=q := by
  change (q.2*(q.1/q.2),q.2)=q
  have hk : 0<q.2 := hq.2
  ext <;> field_simp

theorem physical_effective {s : ℝ} {p : TrGamma.Parameter} (hp : p∈physicalDomain s) :
    physical s (effective p)=p := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · rfl
  · change p 0*p 1/p 0=p 1
    have hk : 0<p 0 := hp.1.1
    field_simp
  · exact hp.2.symm

theorem physicalLog_eq (inverse : Bool) {s : ℝ} (hs : 0<s) {q : ℝ×ℝ} (hq : q∈domain) (d : ℝ) :
    physicalLog inverse s d (physical s q)=criterion d q := by
  have hA : 0<q.1 := hq.1
  have hk : 0<q.2 := hq.2
  cases inverse
  · change TrGamma.logDensity (log s-d) (WithLp.toLp 2 ![q.2,q.1/q.2,s])=_
    rw [GammaPowerLayer.trgamma_split hk (div_pos hA hk) hs,
      show log s-d-log s= -d by ring,show q.2*(q.1/q.2)=q.1 by field_simp]
    unfold criterion TrGammaHeldLayerRate.logDensity
    rw [show q.1/q.2*(-d)= -q.1*d/q.2 by ring]
    ring
  · change InvTrGamma.logDensity (log s+d) (WithLp.toLp 2 ![q.2,q.1/q.2,s])=_
    rw [GammaPowerLayer.invtrgamma_split hk (div_pos hA hk) hs,
      show log s+d-log s=d by ring,show q.2*(q.1/q.2)=q.1 by field_simp]
    unfold criterion TrGammaHeldLayerRate.logDensity
    rw [show -(q.1/q.2)*d= -q.1*d/q.2 by ring]

theorem physical_rate_and_bulk_limit {a s₀ : ℝ} (ha : 0<a) (hs : 0<s₀)
    (inverse : Bool) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω TrGamma.Parameter)
    (hm : MaximizesInProbability s (physicalLog inverse s₀) (physicalDomain s₀) m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω 1)⁻¹) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ m.estimate n ω 0*m.estimate n ω 1) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  have heMeas : Measurable effective := by
    unfold effective
    exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable.mul
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable).prodMk
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable
  let m' : EstimatorSequence Ω (ℝ×ℝ) :=
    ⟨fun n ↦ effective ∘ m.estimate n,fun n ↦ heMeas.comp (m.measurable_estimate n)⟩
  have hm' : MaximizesInProbability s criterion domain m' := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw
    change ¬(m.estimate n ω∈physicalDomain s₀ ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog inverse s₀) n ω)
        (physicalDomain s₀) (m.estimate n ω))
    intro hphys
    apply hw
    obtain ⟨hp,hfit⟩ := hphys
    have he := effective_mem hp
    refine ⟨he,?_⟩
    intro q hq
    have h := hfit (physical_mem hs hq)
    have hEq (d : ℝ) : physicalLog inverse s₀ d (m.estimate n ω)=criterion d (m'.estimate n ω) := by
      rw [← physical_effective hp]
      exact physicalLog_eq inverse hs he d
    change (∑ i∈Finset.range n,physicalLog inverse s₀ (s.obs i ω) (physical s₀ q))≤
      ∑ i∈Finset.range n,physicalLog inverse s₀ (s.obs i ω) (m.estimate n ω) at h
    unfold sampleLogLikelihood
    simp_rw [physicalLog_eq inverse hs hq,hEq] at h
    exact h
  refine ⟨?_,bulk_limit ha s m' hm'⟩
  have hW := width_rate ha s m' hm'
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := hW (η/2) hη2
  refine ⟨R,hR,?_⟩
  filter_upwards [hRt,hm.eventually (Iio_mem_nhds hη2)] with n hn hbad
  have hsub : {ω | R<‖(n:ℝ)*(m.estimate n ω 1)⁻¹‖} ⊆
      {ω | R<‖(n:ℝ)*((m'.estimate n ω).2/(m'.estimate n ω).1)‖}∪
      {ω | ¬(m.estimate n ω∈physicalDomain s₀ ∧
        IsMaxOn (sampleLogLikelihood s (physicalLog inverse s₀) n ω)
          (physicalDomain s₀) (m.estimate n ω))} := by
    intro ω hw
    by_cases hp : m.estimate n ω∈physicalDomain s₀
    · left
      have hk : 0<m.estimate n ω 0 := hp.1.1
      have hb : 0<m.estimate n ω 1 := hp.1.2.1
      have hEq : (m'.estimate n ω).2/(m'.estimate n ω).1=(m.estimate n ω 1)⁻¹ := by
        change m.estimate n ω 0/(m.estimate n ω 0*m.estimate n ω 1)=_
        field_simp
      change R<‖(n:ℝ)*((m'.estimate n ω).2/(m'.estimate n ω).1)‖
      rw [hEq]
      exact hw
    · exact Or.inr (fun h ↦ hp h.1)
  calc
    _≤_ := measure_mono hsub
    _≤_ := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add hn hbad
    _=η := ENNReal.add_halves _

/-- Held physical-scale transformed gamma really does have a finite
maximizer for strictly interior samples. The strict gain at a sufficiently
small shape excludes the sharp-face supremum. -/
theorem finite_attains {n : ℕ} (hn : 0<n) (d : Fin n → ℝ) (hd : ∀ i,0<d i) :
    ∃ p∈domain, IsMaxOn (fun p ↦ ∑ i,criterion (d i) p) domain p := by
  let D := ∑ i,d i
  have hD : 0<D := Finset.sum_pos (fun i _ ↦ hd i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let A := (n:ℝ)/D
  have hA : 0<A := div_pos hnR hD
  let V := ∑ i,(log A-A*d i)
  have hGain := eventually_all.mpr (fun i : Fin n ↦ GammaPowerLayer.held_physical_gain (hd i) hA)
  have hPos : ∀ᶠ k : ℝ in 𝓝[>] 0, 0<k := self_mem_nhdsWithin
  obtain ⟨k₀,hk₀,hpos⟩ := (hPos.and hGain).exists
  change 0<k₀ at hk₀
  let val := ∑ i,criterion (d i) (A,k₀)
  have hV : V<val := by
    apply Finset.sum_lt_sum
    · intro i _
      unfold criterion TrGammaHeldLayerRate.logDensity
      linarith [hpos i]
    · refine ⟨⟨0,hn⟩,Finset.mem_univ _,?_⟩
      unfold criterion TrGammaHeldLayerRate.logDensity
      linarith [hpos ⟨0,hn⟩]
  let m := D/(n:ℝ)
  let L := val/(n:ℝ)
  have hm : 0<m := div_pos hD hnR
  obtain ⟨a₀,a₁,K,ha₀,ha₁,hK,hbounds⟩ := TrGammaHeldLayerRate.rate_shape_bounds m L hm
  have hmean : (n:ℝ)*m≤∑ i,d i := by dsimp [m,D]; field_simp; exact le_rfl
  have hval : (n:ℝ)*L=val := by dsimp [L]; field_simp
  obtain ⟨r₀,hr₀,hsub⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp TrGammaHeldLayerRate.normalizer_small
  change 0<r₀ at hr₀
  let r := min r₀ ((val-V)/(n:ℝ))
  have hr : 0<r := lt_min hr₀ (div_pos (sub_pos.mpr hV) hnR)
  let S := Icc a₀ a₁ ×ˢ Icc r K
  have hS : IsCompact S := isCompact_Icc.prod isCompact_Icc
  have hSD : S⊆domain := fun q hq ↦ ⟨ha₀.trans_le hq.1.1,hr.trans_le hq.2.1⟩
  have hconf (p : ℝ×ℝ) (hp : p∈domain) (hfit : val≤∑ i,criterion (d i) p) : p∈S := by
    have hpA : 0<p.1 := hp.1
    have hpk : 0<p.2 := hp.2
    obtain ⟨hlo,hhi,hkhi⟩ := hbounds hn d hmean p.1 p.2 hpA hpk (by rw [hval]; exact hfit)
    refine ⟨⟨hlo,hhi⟩,⟨?_,hkhi⟩⟩
    by_contra! hbad
    have hb := hsub (show p.2∈Ioc 0 r₀ from ⟨hpk,hbad.le.trans (min_le_left _ _)⟩)
    change GammaPowerLayer.normalizer p.2≤(3/4)*p.2 at hb
    have hk := hbad.trans_le (min_le_right _ _)
    have hsum : (∑ i,criterion (d i) p)≤(∑ i,(log p.1-p.1*d i))+(n:ℝ)*GammaPowerLayer.normalizer p.2 := by
      unfold criterion TrGammaHeldLayerRate.logDensity
      simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
        Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
      linarith [Finset.sum_nonneg (s:=Finset.univ) (fun i _ ↦ (exp_pos (-p.1*d i/p.2)).le)]
    have hbmax : (∑ i,(log p.1-p.1*d i))≤V :=
      GenGammaHeldLayerLimit.bulk_max hn d hd hpA
    have H := (lt_div_iff₀ hnR).mp hk
    have H' := mul_le_mul_of_nonneg_left hb hnR.le
    nlinarith only [hfit,hsum,hbmax,H,H',mul_pos hnR hpk]
  have hnon : S.Nonempty := ⟨(A,k₀),hconf _ ⟨hA,hk₀⟩ le_rfl⟩
  have hcont : ContinuousOn (fun p : ℝ×ℝ ↦ ∑ i,criterion (d i) p) S := by
    apply continuousOn_finsetSum
    intro i _
    have h₁ : ContinuousOn (fun p : ℝ×ℝ ↦ p.1) S := continuous_fst.continuousOn
    have h₂ : ContinuousOn (fun p : ℝ×ℝ ↦ p.2) S := continuous_snd.continuousOn
    have ha (p : ℝ×ℝ) (hp : p∈S) : p.1≠0 := (ha₀.trans_le hp.1.1).ne'
    have hk (p : ℝ×ℝ) (hp : p∈S) : p.2≠0 := (hr.trans_le hp.2.1).ne'
    have hg : ContinuousOn (fun p : ℝ×ℝ ↦ GammaPowerLayer.normalizer p.2) S := by
      intro p hp
      have H : ContinuousAt (fun k : ℝ ↦ log (Gamma (1+k))) p.2 := by
        have hh := (Real.hasDerivAt_Gamma_of_pos (s:=1+p.2)
          (by linarith [hr.trans_le hp.2.1])).continuousAt
        have hc : ContinuousAt (fun k : ℝ ↦ 1+k) p.2 := by fun_prop
        exact (hh.comp hc).log (Gamma_pos_of_pos (by linarith [hr.trans_le hp.2.1])).ne'
      exact (H.neg.comp continuous_snd.continuousAt).continuousWithinAt
    unfold criterion TrGammaHeldLayerRate.logDensity
    exact (((h₁.log ha).sub (h₁.mul continuousOn_const)).add hg).sub
      (Real.continuous_exp.comp_continuousOn ((h₁.neg.mul continuousOn_const).div h₂ hk))
  obtain ⟨p,hp,hmax⟩ := hS.exists_isMaxOn hnon hcont
  refine ⟨p,hSD hp,?_⟩
  intro q hq
  by_cases h : val≤∑ i,criterion (d i) q
  · exact hmax (hconf q hq h)
  · exact (le_of_lt (lt_of_not_ge h)).trans (hmax (hconf (A,k₀) ⟨hA,hk₀⟩ le_rfl))

end Asymptotics.TrGammaHeldLayerTight
