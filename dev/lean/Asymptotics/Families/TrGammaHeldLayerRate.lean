module

public import Asymptotics.Families.GammaPowerLayer
public import Asymptotics.Families.GenGammaHeldLayerSeparation
public import Asymptotics.Families.PowerLayerExperiment

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TrGammaHeldLayerRate

noncomputable def logDensity (d A k : ℝ) : ℝ :=
    log A-A*d+GammaPowerLayer.normalizer k-exp (-A*d/k)

theorem logDensity_physical {A k : ℝ} (hA : 0<A) (hk : 0<k) (d : ℝ) :
    TrGamma.logDensity (-d) (WithLp.toLp 2 ![k,A/k,1]) = logDensity d A k := by
  rw [GammaPowerLayer.trgamma_split hk (div_pos hA hk) one_pos]
  unfold logDensity
  rw [show k*(A/k)=A by field_simp,log_one,sub_zero]
  have he : A/k*(-d)=-A*d/k := by ring
  rw [he]
  ring

theorem normalizer_upper {k : ℝ} (hk : 0<k) :
    GammaPowerLayer.normalizer k≤k-k*log k := by
  have h := TrGamma.gamma_lower hk
  have h' := mul_le_mul_of_nonneg_left h hk.le
  have he : k*(exp (-k)*k^k/k)=exp (-k)*k^k := by field_simp
  rw [he,← Gamma_add_one hk.ne'] at h'
  have hh := log_le_log (by positivity : 0<exp (-k)*k^k) h'
  rw [log_mul (exp_pos _).ne' (rpow_pos_of_pos hk _).ne',log_exp,
    log_rpow hk] at hh
  unfold GammaPowerLayer.normalizer
  rw [add_comm 1 k]
  linarith

theorem normalizer_le_one {k : ℝ} (hk : 0<k) :
    GammaPowerLayer.normalizer k≤1 := by
  have h := log_le_sub_one_of_pos (inv_pos.mpr hk)
  rw [log_inv] at h
  have hh := mul_le_mul_of_nonneg_left h hk.le
  rw [mul_sub,mul_inv_cancel₀ hk.ne',mul_one] at hh
  linarith [normalizer_upper hk]

theorem normalizer_small :
    ∀ᶠ k : ℝ in 𝓝[>] 0, GammaPowerLayer.normalizer k≤(3/4)*k := by
  have h := GammaPowerLayer.normalizer_ratio
  have hγ : eulerMascheroniConstant < (3/4:ℝ) :=
    eulerMascheroniConstant_lt_two_thirds.trans (by norm_num)
  filter_upwards [h.eventually (Iio_mem_nhds hγ),self_mem_nhdsWithin] with k hk (hk0:0<k)
  exact (le_of_lt ((div_lt_iff₀ hk0).mp hk))

/-- The physical held-scale family has no escaping bulk rate or large
gamma shape on data with a positive mean distance and competitive height. -/
theorem rate_shape_bounds (m L : ℝ) (hm : 0<m) :
    ∃ a₀ a₁ K : ℝ, 0<a₀ ∧ 0<a₁ ∧ 0<K ∧
      ∀ {n : ℕ} (hn : 0<n) (d : Fin n → ℝ), (n:ℝ)*m≤∑ i,d i →
        ∀ A k : ℝ, 0<A → 0<k →
          (n:ℝ)*L≤∑ i,logDensity (d i) A k →
          a₀≤A ∧ A≤a₁ ∧ k≤K := by
  let a₀ := exp (L-1)
  let a₁ := 2*(|log (2/m)-L|+1)/m
  let K := max (exp 2) (|L+log m+1|+1)
  have ha₀ : 0<a₀ := exp_pos _
  have ha₁ : 0<a₁ := by dsimp [a₁]; positivity
  have hK : 0<K := (exp_pos _).trans_le (le_max_left _ _)
  refine ⟨a₀,a₁,K,ha₀,ha₁,hK,?_⟩
  intro n hn d hmean A k hA hk hfit
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hU (i : Fin n) : logDensity (d i) A k ≤ log A-A*d i+GammaPowerLayer.normalizer k := by
    unfold logDensity
    linarith [exp_pos (-A*d i/k)]
  have hs := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hU i)
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hs
  have h := mul_le_mul_of_nonneg_left hmean hA.le
  have hL : L≤log A-A*m+GammaPowerLayer.normalizer k := by
    apply le_of_mul_le_mul_left (a:=(n:ℝ)) _ hnR
    nlinarith
  have hL' : L≤log A-A*m+1 := hL.trans (by linarith [normalizer_le_one hk])
  refine ⟨?_,?_,?_⟩
  · unfold a₀
    rw [← exp_log hA]
    have hpos := mul_pos hA hm
    exact exp_le_exp.mpr (by linarith)
  · have hlog := log_le_sub_one_of_pos (show 0<A*m/2 by positivity)
    rw [log_div (mul_pos hA hm).ne' (by norm_num),log_mul hA.ne' hm.ne'] at hlog
    unfold a₁
    rw [show log (2/m)=log 2-log m by rw [log_div (by norm_num) hm.ne']]
    rw [le_div_iff₀ hm]
    linarith [le_abs_self (log 2-log m-L)]
  · by_contra! hkbig
    have hlog : 2<log k := by
      rw [← log_exp (2:ℝ)]
      exact log_lt_log (exp_pos _) ((le_max_left _ _).trans_lt hkbig)
    have hNorm : GammaPowerLayer.normalizer k≤ -k := by
      have h := normalizer_upper hk
      nlinarith [mul_lt_mul_of_pos_left hlog hk]
    have hAlog := log_le_sub_one_of_pos (mul_pos hA hm)
    rw [log_mul hA.ne' hm.ne'] at hAlog
    have H := (le_max_right (exp 2) (|L+log m+1|+1)).trans_lt hkbig
    have hh := le_abs_self (-(L+log m+1))
    rw [abs_neg] at hh
    linarith

noncomputable def genChart (q : ℝ×ℝ) : GenGamma.Parameter :=
    WithLp.toLp 2 ![q.2/q.1*log q.2,sqrt q.2/q.1,1/sqrt q.2]

theorem genChart_log {A k : ℝ} (hA : 0<A) (hk : 0<k) (d : ℝ) :
    GenGamma.logDensity (-d) (genChart (A,k))=logDensity d A k := by
  change UnivariateML.GenGammaTwoPoint.logDensity (k/A*log k) (sqrt k/A) (1/sqrt k) (-d)=_
  rw [GammaPowerLayer.gengamma_physical_shift hk hA (by norm_num : |(1:ℝ)|=1)]
  unfold GammaPowerLayer.kernel logDensity
  rw [one_mul,one_mul,sub_self,sub_zero,show k*(A/k)=A by field_simp]
  rw [show A/k * -d = -A*d/k by ring]
  ring

theorem genChart_continuousOn {a₀ a₁ r K : ℝ} (ha₀ : 0<a₀) (hr : 0<r) :
    ContinuousOn genChart (Icc a₀ a₁ ×ˢ Icc r K) := by
  let S := Icc a₀ a₁ ×ˢ Icc r K
  have h₁ : ContinuousOn (fun q : ℝ×ℝ ↦ q.1) S := continuous_fst.continuousOn
  have h₂ : ContinuousOn (fun q : ℝ×ℝ ↦ q.2) S := continuous_snd.continuousOn
  have hz₁ (q : ℝ×ℝ) (hq : q∈S) : q.1≠0 := (ha₀.trans_le hq.1.1).ne'
  have hz₂ (q : ℝ×ℝ) (hq : q∈S) : q.2≠0 := (hr.trans_le hq.2.1).ne'
  have hs : ContinuousOn (fun q : ℝ×ℝ ↦ sqrt q.2) S :=
    (continuous_sqrt.comp continuous_snd).continuousOn
  have hzs (q : ℝ×ℝ) (hq : q∈S) : sqrt q.2≠0 := (sqrt_pos.mpr (hr.trans_le hq.2.1)).ne'
  unfold genChart
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact (h₂.div h₁ hz₁).mul (h₂.log hz₂)
  · exact hs.div h₁ hz₁
  · exact continuousOn_const.div hs hzs

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Compact transformed-gamma competitors at the power truth lose with
probability tending to one. The proof uses the exact GenGamma chart
and its leaking-mass square-root-ratio separation. -/
theorem compact_shape_exclusion {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {a₀ a₁ r K : ℝ} (ha₀ : 0<a₀) (ha₁ : 0<a₁) (hr : 0<r) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ A∈Icc a₀ a₁, ∀ k∈Icc r K,
        (∑ i : Fin n,logDensity (s.obs i ω) A k) <
          ∑ i : Fin n,(log a-a*s.obs i ω) := by
  let S := Icc a₀ a₁ ×ˢ Icc r K
  let T := genChart '' S
  have hT : IsCompact T := (isCompact_Icc.prod isCompact_Icc).image_of_continuousOn
    (genChart_continuousOn ha₀ hr)
  have hTD : T⊆GenGamma.domain := by
    rintro _ ⟨q,hq,rfl⟩
    exact div_pos (sqrt_pos.mpr (hr.trans_le hq.2.1)) (ha₀.trans_le hq.1.1)
  have hδ : 0<sqrt r/a₁ := div_pos (sqrt_pos.mpr hr) ha₁
  have hlower : ∀ p∈T, sqrt r/a₁≤p 1 := by
    rintro _ ⟨q,hq,rfl⟩
    change sqrt r/a₁≤sqrt q.2/q.1
    exact (div_le_div_of_nonneg_right (sqrt_le_sqrt hq.2.1) ha₁.le).trans
      (div_le_div_of_nonneg_left (sqrt_nonneg _) (ha₀.trans_le hq.1.1) hq.1.2)
  obtain ⟨G,hG,h⟩ := GenGammaHeldLayerSeparation.compact_log_exclusion ha s hT hTD hδ hlower
  refine ⟨G,hG,?_⟩
  intro n ω hn hw A hA k hk
  have H := h n ω hn hw (genChart (A,k)) ⟨(A,k),⟨hA,hk⟩,rfl⟩
  simpa only [genChart_log (ha₀.trans_le hA.1) (hr.trans_le hk.1)] using H

theorem bulk_gap {a a₀ a₁ ε : ℝ} (ha : 0<a) (ha₀ : 0<a₀) (hε : 0<ε) :
    ∃ c>0, ∀ A∈Icc a₀ a₁, ε≤|A-a| → c≤A/a-1-log (A/a) := by
  let S := Icc a₀ a₁ ∩ {A : ℝ | ε≤|A-a|}
  have hS : IsCompact S := isCompact_Icc.inter_right
    (isClosed_le continuous_const (continuous_abs.comp (continuous_id.sub continuous_const)))
  let f (A : ℝ) := A/a-1-log (A/a)
  have hf : ContinuousOn f S := by
    have hq : ContinuousOn (fun A : ℝ ↦ A/a) S := (continuous_id.div_const a).continuousOn
    exact (hq.sub continuousOn_const).sub (hq.log (fun A hA ↦ (div_pos (ha₀.trans_le hA.1.1) ha).ne'))
  by_cases hne : S.Nonempty
  · obtain ⟨A,hA,hmin⟩ := hS.exists_isMinOn hne hf
    have hApos : 0<A := ha₀.trans_le hA.1.1
    have hne' : A/a≠1 := by
      intro h
      have he := (div_eq_iff ha.ne').mp h
      have hdist := hA.2
      rw [one_mul] at he
      change ε≤|A-a| at hdist
      rw [he,sub_self,abs_zero] at hdist
      linarith
    have hp : 0<f A := by
      unfold f
      exact sub_pos.mpr (log_lt_sub_one_of_pos (div_pos hApos ha) hne')
    exact ⟨f A,hp,fun B hB hd ↦ hmin ⟨hB,hd⟩⟩
  · exact ⟨1,one_pos,fun A hA hdist ↦ (hne ⟨A,hA,hdist⟩).elim⟩

/-- Global consistency of all held-scale competitors at least as high
as the true sharp trace. This handles all finite shape/scale escapes,
not merely competitors assumed to be in the boundary chart. -/
theorem held_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (ε : ℝ) (hε : 0<ε) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, 0<n → ω∈G n → ∀ A k : ℝ, 0<A → 0<k →
        (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,logDensity (s.obs i ω) A k →
        |A-a|<ε ∧ k<ε := by
  let := isProbabilityMeasure_expMeasure ha
  let m := a⁻¹/2
  let L := log a-2
  have hm : 0<m := half_pos (inv_pos.mpr ha)
  obtain ⟨a₀,a₁,K,ha₀,ha₁,hK,hbounds⟩ := rate_shape_bounds m L hm
  obtain ⟨c,hc,hgap⟩ := bulk_gap ha ha₀ hε
  obtain ⟨r₀,hr₀,hsub⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp normalizer_small
  change 0<r₀ at hr₀
  let r := min ε (min r₀ (c/4))
  have hr : 0<r := lt_min hε (lt_min hr₀ (by positivity))
  obtain ⟨Gc,hGc,hcompact⟩ := compact_shape_exclusion ha s ha₀ ha₁ (K:=K) hr
  let e := min m (c/(4*(a+a₁+1)))
  have he : 0<e := lt_min hm (by positivity)
  have hmean := s.empiricalMean_tendsto_ae measurable_id
    ((Threshold.exponential_moments ha).1.integrable (by norm_num))
  simp only [id_eq] at hmean
  rw [(Threshold.exponential_moments ha).2.1] at hmean
  let H (n : ℕ) : Set Ω := {ω | |empiricalMean s id n ω-a⁻¹|<e}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have h : AEMeasurable (empiricalMean s id n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      exact nullMeasurableSet_lt (continuous_abs.measurable.comp_aemeasurable (h.sub_const a⁻¹)) aemeasurable_const
    · filter_upwards [hmean] with ω hw
      have h := (hw.sub_const a⁻¹).abs
      simp only [sub_self,abs_zero] at h
      exact h.eventually (Iio_mem_nhds he)
  refine ⟨fun n ↦ Gc n∩H n,?_ ,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hGc.add hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  intro n ω hn hw A k hA hk hfit
  let d : Fin n → ℝ := fun i ↦ s.obs i ω
  let D := ∑ i,d i
  let b := D/(n:ℝ)
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hb : empiricalMean s id n ω=b := by
    unfold empiricalMean
    rw [← Fin.sum_univ_eq_sum_range]
    simp [b,D,d,div_eq_mul_inv,smul_eq_mul,mul_comm]
  have hdev : |b-a⁻¹|<e := by rw [← hb]; exact hw.2
  have hdevm : |b-a⁻¹|<m := hdev.trans_le (min_le_left _ _)
  have hbl : m≤b := by dsimp [m] at *; linarith [(abs_lt.mp hdevm).1]
  have hbu : b≤2*a⁻¹ := by dsimp [m] at *; linarith [(abs_lt.mp hdevm).2,inv_pos.mpr ha]
  have hbEq : b*(n:ℝ)=D := div_mul_cancel₀ _ hnR.ne'
  have hm' : (n:ℝ)*m≤∑ i,d i := by
    change (n:ℝ)*m≤D
    rw [← hbEq]; nlinarith [mul_le_mul_of_nonneg_right hbl hnR.le]
  have hsharp : (n:ℝ)*L≤∑ i,(log a-a*d i) := by
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
      nsmul_eq_mul,← Finset.mul_sum]
    change (n:ℝ)*L≤(n:ℝ)*log a-a*D
    rw [← hbEq]
    have ht := mul_le_mul_of_nonneg_left hbu ha.le
    rw [show a*(2*a⁻¹)=2 by field_simp] at ht
    dsimp [L]
    nlinarith [mul_le_mul_of_nonneg_right ht hnR.le]
  have hfit' : (∑ i,(log a-a*d i))≤∑ i,logDensity (d i) A k := hfit
  obtain ⟨hlo,hhi,hkHi⟩ := hbounds hn d hm' A k hA hk (hsharp.trans hfit')
  have hkR : k<r := by
    by_contra! h
    exact (not_lt_of_ge hfit') (hcompact n ω hn hw.1 A ⟨hlo,hhi⟩ k ⟨h,hkHi⟩)
  have hkε : k<ε := hkR.trans_le (min_le_left _ _)
  refine ⟨?_,hkε⟩
  by_contra! hbad
  have hgap' := hgap A ⟨hlo,hhi⟩ hbad
  have hnorm := hsub (show k∈Ioc 0 r₀ from ⟨hk,hkR.le.trans ((min_le_right _ _).trans (min_le_left _ _))⟩)
  change GammaPowerLayer.normalizer k≤(3/4)*k at hnorm
  have hnorm' : GammaPowerLayer.normalizer k≤c/4 := by
    have hk' : k≤c/4 := hkR.le.trans ((min_le_right _ _).trans (min_le_right _ _))
    linarith
  have hU (i : Fin n) : logDensity (d i) A k≤log A-A*d i+GammaPowerLayer.normalizer k := by
    unfold logDensity
    linarith [exp_pos (-A*d i/k)]
  have hs := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hU i)
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hs hfit'
  change _≤(n:ℝ)*log A-A*D+(n:ℝ)*GammaPowerLayer.normalizer k at hs
  change (n:ℝ)*log a-a*D≤_ at hfit'
  have hfitMean : log a-a*b≤log A-A*b+GammaPowerLayer.normalizer k := by
    have ht := hfit'.trans hs
    rw [← hbEq] at ht
    apply le_of_mul_le_mul_left (a:=(n:ℝ)) _ hnR
    nlinarith only [ht]
  have hδ : |a-A| * |b-a⁻¹|≤c/4 := by
    have hA' : |a-A|≤a+a₁+1 := by
      rw [abs_le]
      constructor <;> linarith
    have hdev' := hdev.le.trans (min_le_right _ _)
    have H := mul_le_mul hA' hdev' (abs_nonneg _) (by positivity : 0≤a+a₁+1)
    exact H.trans_eq (by field_simp)
  rw [log_div hA.ne' ha.ne'] at hgap'
  have hδ' : (a-A)*(b-a⁻¹)≤c/4 := by
    have h := le_abs_self ((a-A)*(b-a⁻¹))
    rw [abs_mul] at h
    exact h.trans hδ
  have heq : a*a⁻¹=1 := mul_inv_cancel₀ ha.ne'
  rw [div_eq_mul_inv] at hgap'
  linarith

end Asymptotics.TrGammaHeldLayerRate
