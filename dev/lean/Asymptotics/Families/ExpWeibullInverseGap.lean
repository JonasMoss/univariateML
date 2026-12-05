module

public import Asymptotics.Families.ExpWeibullInverseLaw
public import Asymptotics.Families.WeibullClanLargeShape
public import Asymptotics.Families.WeibullClanCompactKL

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.ExpWeibull
open WeibullClan
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

@[expose] noncomputable def inverseGap {p : Param} (s : IIDSample P (logChartLaw p))
    (n : ℕ) (w : Ω) (q : ℝ × ℝ) :=
  empiricalMean s (fun y ↦ logChartDensity y p) n w -
    empiricalMean s (fun y ↦ inverseLog y q) n w

/-- Both fixed tails occur with positive empirical frequencies; hence
all locations have a common coercive empirical absolute distance. -/
theorem mean_abs_lower {p : Param} (hp : p∈chartDomain) (s : IIDSample P (logChartLaw p)) :
    ∃ c>0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ μ : ℝ, c*(1+|μ|)≤
        empiricalMean s (fun y ↦ |y-μ|) n w := by
  let ν := logChartLaw p
  letI : IsProbabilityMeasure ν := logChartLaw_probability hp.1 hp.2
  let f : ℝ → ℝ := (Iic (-1)).indicator (fun _ ↦ 1)
  let g : ℝ → ℝ := (Ici 1).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Iic
  have hg : Measurable g := measurable_const.indicator measurableSet_Ici
  have hfi : Integrable f ν := (integrable_const _).indicator measurableSet_Iic
  have hgi : Integrable g ν := (integrable_const _).indicator measurableSet_Ici
  have hL := (logChartDensity_continuous p).measurable
  have hleft : 0<ν (Iic (-1)) :=
    (density_interval_pos hL (show (-2:ℝ) < -1 by norm_num)).trans_le (measure_mono fun _ h ↦ h.2.le)
  have hright : 0<ν (Ici 1) :=
    (density_interval_pos hL (show (1:ℝ)<2 by norm_num)).trans_le (measure_mono fun _ h ↦ h.1.le)
  have hF : 0<∫ y,f y ∂ν := by
    unfold f
    rw [integral_indicator measurableSet_Iic,setIntegral_const,smul_eq_mul,mul_one]
    exact ENNReal.toReal_pos hleft.ne' (measure_ne_top _ _)
  have hG : 0<∫ y,g y ∂ν := by
    unfold g
    rw [integral_indicator measurableSet_Ici,setIntegral_const,smul_eq_mul,mul_one]
    exact ENNReal.toReal_pos hright.ne' (measure_ne_top _ _)
  let c := min (∫ y,f y ∂ν) (∫ y,g y ∂ν)/2
  have hc : 0<c := half_pos (lt_min hF hG)
  let G (n : ℕ) : Set Ω := {w | 0<n ∧ c<empiricalMean s f n w ∧ c<empiricalMean s g n w}
  have hm {u : ℝ → ℝ} (hu : Measurable u) (n : ℕ) :
      AEMeasurable (empiricalMean s u n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hu.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  refine ⟨c,hc,G,?_,?_⟩
  · apply nullEvent_failure
    · intro n
      by_cases hn : 0<n
      · simpa [G,hn,← Set.ofPred_and] using
          (nullMeasurableSet_lt (aemeasurable_const (b:=c)) (hm hf n)).inter
          (nullMeasurableSet_lt (aemeasurable_const (b:=c)) (hm hg n))
      · simp [G,hn]
    · filter_upwards [s.empiricalMean_tendsto_ae hf hfi,s.empiricalMean_tendsto_ae hg hgi] with w hw hw'
      filter_upwards [eventually_gt_atTop (0:ℕ),
        hw.eventually (Ioi_mem_nhds (show c<∫ y,f y ∂ν by unfold c; linarith [min_le_left (∫ y,f y ∂ν) (∫ y,g y ∂ν)])),
        hw'.eventually (Ioi_mem_nhds (show c<∫ y,g y ∂ν by unfold c; linarith [min_le_right (∫ y,f y ∂ν) (∫ y,g y ∂ν)]))] with n hn h1 h2
      exact ⟨hn,h1,h2⟩
  · intro n w hw
    refine ⟨hw.1,?_⟩
    intro μ
    have hpoint (y : ℝ) : (1+|μ|)*(if 0≤μ then f y else g y)≤|y-μ| := by
      by_cases hμ : 0≤μ
      · rw [if_pos hμ]
        by_cases hy : y≤ -1
        · simp [f,hy,abs_of_nonneg hμ,abs_of_nonpos (by linarith : y-μ≤0)]
          linarith
        · simp [f,hy]
      · rw [if_neg hμ]
        by_cases hy : 1≤y
        · simp [g,hy,abs_of_nonpos (le_of_not_ge hμ),abs_of_nonneg (by linarith : 0≤y-μ)]
        · simp [g,hy]
    have H := Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ hpoint (s.obs i w)
    rw [← Finset.mul_sum] at H
    have hnR : (0:ℝ)≤n := by positivity
    have H' := mul_le_mul_of_nonneg_left H (inv_nonneg.mpr hnR)
    rw [empiricalMean,smul_eq_mul]
    by_cases hμ : 0≤μ
    · simp only [if_pos hμ] at H'
      have hh := mul_le_mul_of_nonneg_left hw.2.1.le (show 0≤1+|μ| by positivity)
      unfold empiricalMean at hh
      simp only [smul_eq_mul] at hh
      nlinarith
    · simp only [if_neg hμ] at H'
      have hh := mul_le_mul_of_nonneg_left hw.2.2.le (show 0≤1+|μ| by positivity)
      unfold empiricalMean at hh
      simp only [smul_eq_mul] at hh
      nlinarith

theorem inverse_confines {p : Param} (hp : p∈chartDomain) (s : IIDSample P (logChartLaw p)) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K⊆inverseDomain ∧
      ∃ δ>0, Excludes P (inverseGap s) (inverseDomain\K) δ := by
  obtain ⟨c,hc,G,hG,habs⟩ := mean_abs_lower hp s
  let T := ∫ y,logChartDensity y p ∂logChartLaw p
  let M := T-1
  let R := max 1 (4/c*(|M|+|log (c/4)|+1))
  let a := exp M
  let B := (2*(|log R|+|M|+1))/(c*a)
  let K := Icc a R ×ˢ Icc (-B) B
  have hR : 0<R := zero_lt_one.trans_le (le_max_left _ _)
  have ha : 0<a := exp_pos _
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hKD : K⊆inverseDomain := fun q hq ↦ ha.trans_le hq.1.1
  let U (n : ℕ) : Set Ω := {w | T-1/2<empiricalMean s (fun y ↦ logChartDensity y p) n w}
  have hU : Tendsto (fun n ↦ P (U n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have H : AEMeasurable (empiricalMean s (fun y ↦ logChartDensity y p) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (logChartDensity_continuous p).measurable.comp_aemeasurable (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹
      exact nullMeasurableSet_lt aemeasurable_const H
    · filter_upwards [s.empiricalMean_tendsto_ae (logChartDensity_continuous p).measurable
        (expweibull_truth_log_integrable hp)] with w hw
      exact hw.eventually (Ioi_mem_nhds (show T-1/2<T by linarith))
  refine ⟨K,hK,hKD,1/2,by norm_num,fun n ↦ G n∩U n,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hG.add hU) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  · intro n w hw q hq
    have hqD : q∈inverseDomain := hq.1
    have hk : 0<q.1 := hqD
    have ⟨hn,hmean⟩ := habs n w hw.1
    have hnR : (0:ℝ)<n := by exact_mod_cast hn
    have hbound : empiricalMean s (fun y ↦ inverseLog y q) n w≤
        log q.1-q.1*c*(1+|q.2|)/2 := by
      have H := Finset.sum_le_sum (s:=Finset.range n) fun i _ ↦ inverseLog_upper hqD (s.obs i w)
      rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at H
      have hsum : (∑ i∈Finset.range n,q.1*|s.obs i w-q.2|/2)=
          q.1/2*(∑ i∈Finset.range n,|s.obs i w-q.2|) := by rw [Finset.mul_sum]; apply Finset.sum_congr rfl; intro i _; ring
      rw [hsum] at H
      have H' := mul_le_mul_of_nonneg_left H (inv_nonneg.mpr hnR.le)
      rw [mul_sub,← mul_assoc,inv_mul_cancel₀ hnR.ne',one_mul] at H'
      have hM := mul_le_mul_of_nonneg_left (hmean q.2) (by positivity : 0≤q.1/2)
      unfold empiricalMean at *
      simp only [smul_eq_mul] at *
      nlinarith only [H',hM]
    have hstrict : empiricalMean s (fun y ↦ inverseLog y q) n w<M := by
      by_contra! h
      have hlog : M≤log q.1 := by
        linarith [mul_nonneg (mul_nonneg hk.le hc.le) (show 0≤1+|q.2| by positivity)]
      have hka : a≤q.1 := by unfold a; rw [← exp_log hk]; exact exp_le_exp.mpr hlog
      have H := log_le_sub_one_of_pos (mul_pos hk (show 0<c/4 by positivity))
      rw [log_mul hk.ne' (show c/4≠0 by positivity)] at H
      have hkr : q.1≤R := by
        have h' : q.1*c/4≤|M|+|log (c/4)|+1 := by
          nlinarith only [h,hbound,H,neg_abs_le M,neg_abs_le (log (c/4)),
            mul_nonneg (mul_nonneg hk.le hc.le) (abs_nonneg q.2)]
        apply le_trans _ (le_max_right 1 _)
        have H' : q.1≤4/c*(|M|+|log (c/4)|+1) := by
          rw [div_mul_eq_mul_div]
          apply (le_div_iff₀ hc).mpr
          linarith
        exact H'
      have hloc : |q.2|≤B := by
        have hlogR := log_le_log hk hkr
        have H := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hka hc.le) (abs_nonneg q.2)
        have H' : c*a*|q.2|≤2*(|log R|+|M|+1) := by
          nlinarith only [h,hbound,hlogR,H,le_abs_self (log R),neg_abs_le M,mul_nonneg hk.le hc.le]
        apply (le_div_iff₀ (mul_pos hc ha)).mpr
        simpa [mul_comm,mul_left_comm,mul_assoc] using H'
      exact hq.2 ⟨⟨hka,hkr⟩,abs_le.mp hloc⟩
    unfold inverseGap
    have H := hw.2
    change T-1/2<empiricalMean s (fun y ↦ logChartDensity y p) n w at H
    unfold M at hstrict
    linarith

theorem inverse_compact_excludes {p : Param} (hp : p∈chartDomain)
    (s : IIDSample P (logChartLaw p)) {K : Set (ℝ × ℝ)}
    (hK : IsCompact K) (hKD : K⊆inverseDomain) :
    ∃ δ>0, Excludes P (inverseGap s) K δ := by
  classical
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=Prod.fst) continuous_fst.continuousOn
  have hub (y : ℝ) (q : ℝ × ℝ) (hq : q∈K) : inverseLog y q≤log (max 1 B) := by
    have hk : 0<q.1 := hKD hq
    have H := inverseLog_upper (hKD hq) y
    have H' := log_le_log hk ((hB ⟨q,hq,rfl⟩).trans (le_max_right 1 B))
    linarith [mul_nonneg hk.le (abs_nonneg (y-q.2))]
  letI : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (exp (logChartDensity x p)))) := logChartLaw_probability hp.1 hp.2
  have hsep (q : K) : ∃ U : Set (ℝ × ℝ), ∃ g : ℝ → ℝ, IsOpen U ∧ q.val∈U ∧
      Measurable g ∧ Integrable g (logChartLaw p) ∧
      (∀ᵐ y ∂logChartLaw p, ∀ r∈K∩U, inverseLog y r≤g y) ∧
      (∫ y,g y ∂logChartLaw p)<∫ y,logChartDensity y p ∂logChartLaw p := by
    obtain ⟨f,hfm,hfi,hfb,hgap⟩ := strict_kl_floor (logChartDensity_continuous p)
      (inverseLog_continuous q.val) (inverseLog_ne_truth hp (hKD q.prop))
      (logChartDensity_integrable hp.1 hp.2) (logChartDensity_integral hp.1 hp.2)
      (inverseLog_integrable (hKD q.prop)) (inverseLog_integral (hKD q.prop))
      (expweibull_truth_log_integrable hp)
    apply exists_integrable_neighborhood_envelope (domain:=K) (embed:=id)
      (L:=inverseLog) (fun r _ ↦ (inverseLog_continuous r).measurable)
      (fun y ↦ (inverseLog_continuousOn y).mono hKD)
      hfm hfi (integrable_const (log (max 1 B))) (ae_of_all _ hub) ?_ hgap
    apply ae_of_all
    intro y ε hε
    have H := ((inverseLog_continuousOn y).mono hKD) q.val q.prop
    have h : ∀ᶠ z in 𝓝[K] q.val, inverseLog y z<f y+ε :=
      H.eventually (Iio_mem_nhds (by linarith [hfb y]))
    refine ⟨{z | z∈K → inverseLog y z<f y+ε},eventually_nhdsWithin_iff.mp h,?_⟩
    exact fun z hz ↦ (hz.2 hz.1).le
  choose U g ho hz hm hi hb hg using hsep
  obtain ⟨F,hF⟩ := hK.elim_finite_subcover U ho
    (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  let L (y : ℝ) (q : Option (ℝ × ℝ)) := q.elim (logChartDensity y p) (inverseLog y)
  have hE (i : K) : ∃ δ>0, Excludes P (inverseGap s) (K∩U i) δ := by
    obtain ⟨δ,hδ,G,hG,h⟩ := excludes_of_envelope s (L:=L) (truth:=none)
      (S:=some '' (K∩U i)) (logChartDensity_continuous p).measurable
      (expweibull_truth_log_integrable hp) (hm i) (hi i)
      (by filter_upwards [hb i] with y hy; rintro _ ⟨r,hr,rfl⟩; exact hy r hr) (hg i)
    exact ⟨δ,hδ,G,hG,fun n w hw q hq ↦ h n w hw (some q) ⟨q,hq,rfl⟩⟩
  obtain ⟨δ,hδ,h⟩ := excludes_finite F (fun i ↦ K∩U i) (fun i _ ↦ hE i)
  refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
  intro z hz'
  obtain ⟨i,hi⟩ := mem_iUnion.mp (hF hz')
  obtain ⟨hit,hiU⟩ := mem_iUnion.mp hi
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hit,hz',hiU⟩⟩

/-- Wrong-family separation is uniform even after optimizing both inverse
Weibull coefficients over their entire, noncompact parameter domain. -/
theorem inverse_full_excludes {p : Param} (hp : p∈chartDomain)
    (s : IIDSample P (logChartLaw p)) :
    ∃ δ>0, Excludes P (inverseGap s) inverseDomain δ := by
  obtain ⟨K,hK,hKD,a,ha,hA⟩ := inverse_confines hp s
  obtain ⟨b,hb,hB⟩ := inverse_compact_excludes hp s hK hKD
  refine ⟨min a b,lt_min ha hb,(hA.union hB).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q∈K
  · exact Or.inr h
  · exact Or.inl ⟨hq,h⟩

end Asymptotics.ExpWeibull
end
