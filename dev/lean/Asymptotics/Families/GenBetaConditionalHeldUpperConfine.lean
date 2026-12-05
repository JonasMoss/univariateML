module

public import Asymptotics.Families.GenBetaConditionalHeldUpperFaces

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GenBetaConditionalHeldUpperConfine
open GenBetaPowerLocal GenBetaConditionalHeldUpperBounds GenBetaConditionalHeldUpperFaces
open GenBetaConditionalHeldLowerBounds
open GenBetaConditionalHeldLower (meanLL meanLL_eq)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem rate_box {c m G : ℝ} (hc : 0<c) (hc1 : c<1) (hm : 0<m) (hG : 0≤G) (L C : ℝ) :
    ∃ l>0,∃ u≥l,∀ r>0,
      L≤C+c*log r+(1-c)*log (1+r)-r*m+(2-c)*G → r∈Icc l u := by
  let K := C+(1-c)*log 2+(2-c)*G
  have hsmall : Tendsto (fun r : ℝ ↦ c*log r+K) (𝓝[>] 0) atBot :=
    tendsto_atBot_add_const_right _ _ (tendsto_log_nhdsGT_zero.const_mul_atBot hc)
  obtain ⟨l,hl,hlt⟩ := (nhdsGT_basis (0:ℝ)).eventually_iff.mp
    (show ∀ᶠ r : ℝ in 𝓝[>] 0,r≤1 ∧ c*log r+K<L from by
      filter_upwards [(nhdsGT_basis (0:ℝ)).mem_of_mem zero_lt_one,hsmall.eventually_lt_atBot L] with r hr h
      exact ⟨hr.2.le,h⟩)
  obtain ⟨u,hu⟩ := eventually_atTop.mp
    (show ∀ᶠ r : ℝ in atTop,1≤r ∧ log r-m*r+K<L from by
      filter_upwards [eventually_ge_atTop (1:ℝ),(log_minus_linear hm K).eventually_lt_atBot L] with r hr h
      exact ⟨hr,h⟩)
  refine ⟨l,hl,max u l,le_max_right _ _,fun r hr h ↦ ⟨?_,?_⟩⟩
  · by_contra! h'
    obtain ⟨hr1,hL⟩ := hlt ⟨hr,h'⟩
    have H := log_le_log (show 0<1+r by positivity) (show 1+r≤2 by linarith)
    dsimp [K] at hL
    nlinarith [mul_le_mul_of_nonneg_left H (show 0≤1-c by linarith),mul_pos hr hm]
  · by_contra! h'
    obtain ⟨hr1,hL⟩ := hu r ((le_max_left _ _).trans h'.le)
    have H := log_le_log (show 0<1+r by positivity) (show 1+r≤2*r by linarith)
    rw [log_mul (by norm_num : (2:ℝ)≠0) hr.ne'] at H
    dsimp [K] at hL
    nlinarith [mul_le_mul_of_nonneg_left H (show 0≤1-c by linarith)]

theorem mean_gamma_eq {p : V} (hp : p∈positiveDomain) (c r : ℝ) :
    (∫ z,gammaFace c r z ∂law p)=
      c*log r-log (Gamma c)-r*(∫ z,exp z ∂law p)+c*(∫ z,z ∂law p) := by
  let := law_isProbabilityMeasure hp
  have he : Integrable exp (law p) := by simpa using integrable_exp hp (t:=1) (by linarith [hp.2.2])
  unfold gammaFace
  have hI := integral_add ((integrable_const (c*log r-log (Gamma c))).sub (he.const_mul r)) ((integrable_obs hp).const_mul c)
  change (∫ z,c*log r-log (Gamma c)-r*exp z+c*z ∂law p)=_ at hI
  rw [hI]
  have hJ := integral_sub (integrable_const (c*log r-log (Gamma c))) (he.const_mul r)
  change (∫ z, c*log r-log (Gamma c)-r*exp z ∂law p)+(∫ z,c*z ∂law p)=_
  rw [hJ,integral_const,probReal_univ,one_smul,integral_const_mul,integral_const_mul]

theorem mean_exponential_eq {p : V} (hp : p∈positiveDomain) (r : ℝ) :
    (∫ z,exponentialFace r z ∂law p)=log r-r*(∫ z,exp z ∂law p)+(∫ z,z ∂law p) := by
  simp_rw [exponentialFace_eq,mean_gamma_eq hp,Gamma_one,log_one,one_mul,sub_zero]

/-- Uniform strictly positive population gap to both rate faces over a
fixed positive compact rate interval. -/
theorem faces_margin {p : V} (hp : p∈positiveDomain) (ha : p 2<1) {l u : ℝ}
    (hl : 0<l) (hlu : l≤u) :
    ∃ δ>0,∀ r∈Icc l u,
      (∫ z,gammaFace (p 2) r z ∂law p)≤(∫ z,logDensity z p ∂law p)-δ ∧
      (∫ z,exponentialFace r z ∂law p)≤(∫ z,logDensity z p ∂law p)-δ := by
  let G r := ∫ z,gammaFace (p 2) r z ∂law p
  let E r := ∫ z,exponentialFace r z ∂law p
  have hG : ContinuousOn G (Icc l u) := by
    have h : G=fun r ↦ p 2*log r-log (Gamma (p 2))-r*(∫ z,exp z ∂law p)+p 2*(∫ z,z ∂law p) :=
      funext (mean_gamma_eq hp (p 2))
    rw [h]
    have hc : ContinuousOn log (Icc l u) := continuousOn_log.mono (fun _ hz ↦ (hl.trans_le hz.1).ne')
    fun_prop
  have hE : ContinuousOn E (Icc l u) := by
    have h := funext (mean_exponential_eq hp)
    change E=_ at h
    rw [h]
    have hc : ContinuousOn log (Icc l u) := continuousOn_log.mono (fun _ hz ↦ (hl.trans_le hz.1).ne')
    fun_prop
  obtain ⟨a,haM,haMax⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr hlu) hG
  obtain ⟨b,hbM,hbMax⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr hlu) hE
  have hGa := gamma_gap hp hp.2.2 ha (hl.trans_le haM.1)
  have hEb := exponential_gap hp ha (hl.trans_le hbM.1)
  let δ := min ((∫ z,logDensity z p ∂law p)-G a) ((∫ z,logDensity z p ∂law p)-E b)
  refine ⟨δ,lt_min (sub_pos.mpr hGa) (sub_pos.mpr hEb),fun r hr ↦ ⟨?_,?_⟩⟩
  · have H := haMax hr
    change G r≤G a at H
    dsimp [δ]
    change G r≤_
    linarith [min_le_left ((∫ z,logDensity z p ∂law p)-G a) ((∫ z,logDensity z p ∂law p)-E b)]
  · have H := hbMax hr
    change E r≤E b at H
    dsimp [δ]
    change E r≤_
    linarith [min_le_right ((∫ z,logDensity z p ∂law p)-G a) ((∫ z,logDensity z p ∂law p)-E b)]

theorem penalty_expectation_zero {p : V} (hp : p∈positiveDomain) :
    Tendsto (fun a : ℝ ↦ ∫ z,-log (Kumar.base a z) ∂law p) atTop (𝓝 0) := by
  let := law_isProbabilityMeasure hp
  have hconv (z : ℝ) : Tendsto (fun a : ℝ ↦ -log (Kumar.base a z)) atTop (𝓝 0) := by
    have H := tendsto_exp_atBot.comp (tendsto_id.const_mul_atTop_of_neg (neg_neg_of_pos (exp_pos z)))
    have H' : Tendsto (fun a : ℝ ↦ Kumar.base a z) atTop (𝓝 1) := by
      unfold Kumar.base
      simpa [Function.comp_def,neg_mul,mul_comm] using (tendsto_const_nhds (x:=(1:ℝ))).sub H
    simpa using ((continuousAt_log one_ne_zero).tendsto.comp H').neg
  have hI : Integrable (fun z ↦ |z|+log 2) (law p) := (integrable_obs hp).abs.add (integrable_const _)
  rw [show (0:ℝ)=(∫ _ : ℝ,(0:ℝ) ∂law p) by simp]
  apply tendsto_integral_filter_of_dominated_convergence (bound:=fun z : ℝ ↦ |z|+log 2)
  · exact Eventually.of_forall fun a ↦ by
      exact (measurable_log.comp (show Measurable (Kumar.base a) by unfold Kumar.base; fun_prop)).neg.aestronglyMeasurable
  · filter_upwards [eventually_ge_atTop (1:ℝ)] with a ha
    exact ae_of_all _ fun z ↦ by
      have ha0 := zero_lt_one.trans_le ha
      have H := log_le_log (Kumar.base_pos one_pos z) (base_mono ha z)
      rw [Real.norm_eq_abs,abs_of_nonneg (Kumar.log_base_bounds ha0 z).1]
      have HH := (Kumar.log_base_bounds one_pos z).2
      norm_num at HH
      linarith
  · exact hI
  · exact ae_of_all _ hconv



theorem mean_rate_bound {p : V} (hp : p∈positiveDomain) {c C : ℝ} (hpc : p 2=c)
    (H : ∀ z,logDensity z p≤C+c*log (tailRate p)+(1-c)*log (1+tailRate p)-
      tailRate p*exp z+(1-c)*|z|+z)
    {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) :
    meanLL d p≤C+c*log (tailRate p)+(1-c)*log (1+tailRate p)-
      tailRate p*avg (fun i ↦ exp (d i))+(1-c)*avg (fun i ↦ |d i|)+avg d := by
  have hN : (0:ℝ)<n := Nat.cast_pos.mpr hn
  have H' := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ H (d i))
  unfold meanLL avg
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at H'
  -- direct multiplication by the positive reciprocal
  have HH := mul_le_mul_of_nonneg_left H' (inv_nonneg.mpr hN.le)
  convert HH using 1
  field_simp [hN.ne']

theorem empirical_gamma {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (c r : ℝ) :
    (n:ℝ)⁻¹*∑ i,gammaFace c r (d i)=
      c*log r-log (Gamma c)-r*avg (fun i ↦ exp (d i))+c*avg d := by
  unfold gammaFace avg
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']

theorem empirical_exponential {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) (r : ℝ) :
    (n:ℝ)⁻¹*∑ i,exponentialFace r (d i)=log r-r*avg (fun i ↦ exp (d i))+avg d := by
  simp_rw [exponentialFace_eq,empirical_gamma hn,Gamma_one,log_one,one_mul,sub_zero]

theorem mean_gamma_error {p : V} (hp : p∈positiveDomain) {c : ℝ} (hc : 0<c) (hc1 : c<1)
    (hpc : p 2=c) {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) :
    meanLL d p≤(n:ℝ)⁻¹*(∑ i,gammaFace c (tailRate p) (d i))+
      |log (Gamma (p 1+c))-log (Gamma (p 1))-c*log (p 1)|+
      (1-c)*p 0*avg (fun i ↦ exp (d i)) := by
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦
    (le_abs_self _).trans (gamma_error hc hc1 hp hpc (d i)))
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at H
  unfold meanLL avg
  have HH := mul_le_mul_of_nonneg_left H (inv_nonneg.mpr (Nat.cast_nonneg n))
  have hN : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  field_simp [hN] at HH ⊢
  nlinarith

theorem mean_exponential_error {p : V} (hp : p∈positiveDomain) {c A : ℝ} (hc : 0<c) (hc1 : c<1)
    (hpc : p 2=c) (hA : 0<A) (ha : A≤p 0) {n : ℕ} (hn : 0<n) (d : Fin n→ℝ) :
    meanLL d p≤(n:ℝ)⁻¹*(∑ i,exponentialFace (tailRate p) (d i))+
      |log (Gamma (c+p 1))-log (Gamma (p 1))-log (p 1)-log (Gamma c)|+
      (1-c)*avg (fun i ↦ -log (Kumar.base A (d i))) := by
  have Hb (z : ℝ) : -log (Kumar.base (p 0) z)≤ -log (Kumar.base A z) :=
    neg_le_neg (log_le_log (Kumar.base_pos hA z) (base_mono ha z))
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦
    ((le_abs_self _).trans (exponential_error hc hc1 hp hpc (d i))).trans
      (add_le_add_right (mul_le_mul_of_nonneg_left (Hb (d i)) (by linarith : 0≤1-c)) _))
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at H
  unfold meanLL avg
  have HH := mul_le_mul_of_nonneg_left H (inv_nonneg.mpr (Nat.cast_nonneg n))
  have hN : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  field_simp [hN] at HH ⊢
  nlinarith



set_option maxHeartbeats 600000 in
/-- Both gamma and exponential escapes are excluded uniformly after
confining the product rate. The result is on the whole positive
shape-power slice with upper shape held subunit. -/
theorem confines_held_upper {p : V} (hp : p∈domain) (ha : p 2<1) (s : IIDSample P (law p)) :
    ∃ K : Set V,IsCompact K ∧ K⊆positiveDomain ∧ p∈K ∧
      ∃ δ>0,Excludes P (meanGap s logDensity p) {q | q∈positiveDomain ∧ q 2=p 2 ∧ q∉K} δ := by
  let := law_isProbabilityMeasure hp.1
  let c := p 2
  have hc : 0<c := hp.1.2.2
  let m := ∫ z,exp z ∂law p
  let g := ∫ z,z ∂law p
  let l := ∫ z,logDensity z p ∂law p
  let G := (∫ z,|z| ∂law p)+1
  have hi : Integrable exp (law p) := by simpa using integrable_exp hp.1 (t:=1) (by linarith [hp.1.2.2])
  have hm : 0<m := by
    apply (integral_pos_iff_support_of_nonneg (fun x ↦ (exp_pos x).le) hi).mpr
    rw [show Function.support exp=univ by ext x; simp [Function.mem_support,exp_ne_zero]]
    simp
  have hG : 0<G := by dsimp [G]; linarith [integral_nonneg (μ:=law p) (fun z : ℝ ↦ abs_nonneg z)]
  obtain ⟨C,hC⟩ := rate_majorant hc ha
  obtain ⟨lo,hlo,up,hup,hbox⟩ := rate_box hc ha (half_pos hm) hG.le (l-1) C
  have hup0 : 0<up := hlo.trans_le hup
  obtain ⟨δ,hδ,hface⟩ := faces_margin hp.1 ha hlo hup
  let ε := min (1/8) (δ/16)
  have hε : 0<ε := lt_min (by norm_num) (by positivity)
  have hεδ : 16*ε≤δ := by dsimp [ε]; linarith [min_le_right (1/8:ℝ) (δ/16)]
  have hε1 : ε≤1/8 := min_le_left _ _
  obtain ⟨t,ht⟩ := eventually_atTop.mp
    ((UnivariateML.Endpoint3GammaRatio.log_gamma_ratio c hc).eventually
      (Metric.ball_mem_nhds 0 hε))
  let A := min (lo/(max t 1)) (ε/(2*m*(1-c)))
  have hA : 0<A := lt_min (div_pos hlo (zero_lt_one.trans_le (le_max_right _ _)))
    (div_pos hε (by positivity [hm,show 0<1-c by linarith]))
  obtain ⟨v,hv,hvt⟩ := (nhdsGT_basis (0:ℝ)).eventually_iff.mp
    ((UnivariateML.Endpoint3GammaRatio.log_gamma_ratio_at_zero hc).eventually (Metric.ball_mem_nhds 0 hε))
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp ((penalty_expectation_zero hp.1).eventually
    (Iio_mem_nhds hε))
  let B := max (max A 1) (max B₀ (2*up/v))
  have hB : 0<B := zero_lt_one.trans_le ((le_max_right _ _).trans (le_max_left _ _))
  have hBA : A≤B := (le_max_left _ _).trans (le_max_left _ _)
  have hpen : (∫ z,-log (Kumar.base B z) ∂law p)<ε :=
    hB₀ B ((le_max_left _ _).trans (le_max_right _ _))
  have hpi : Integrable (fun z ↦ -log (Kumar.base B z)) (law p) := by
    apply ((integrable_obs hp.1).abs.add (integrable_const (log (1+B⁻¹)))).mono'
    · exact (measurable_log.comp (show Measurable (Kumar.base B) by unfold Kumar.base; fun_prop)).neg.aestronglyMeasurable
    · exact ae_of_all _ fun z ↦ by
        rw [Real.norm_eq_abs,abs_of_nonneg (Kumar.log_base_bounds hB z).1]
        exact (Kumar.log_base_bounds hB z).2
  let K₀ := {q : V | q 0∈Icc A B ∧ q 2=c ∧ tailRate q∈Icc lo up}
  have hK0 : IsCompact K₀ := by
    let f (z : ℝ×ℝ) : V := WithLp.toLp 2 ![z.1,z.2/z.1,c]
    have hf : ContinuousOn f (Icc A B ×ˢ Icc lo up) := by
      intro x hx
      apply ContinuousAt.continuousWithinAt
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
      apply continuousAt_pi.mpr
      intro i
      fin_cases i <;> fun_prop (disch := exact (hA.trans_le hx.1.1).ne')
    have he : f '' (Icc A B ×ˢ Icc lo up)=K₀ := by
      ext q
      constructor
      · rintro ⟨z,hz,rfl⟩
        refine ⟨hz.1,rfl,?_⟩
        change z.1*(z.2/z.1)∈Icc lo up
        rw [mul_div_cancel₀ _ (hA.trans_le hz.1.1).ne']
        exact hz.2
      · rintro ⟨h0,h2,hr⟩
        refine ⟨(q 0,tailRate q),⟨h0,hr⟩,?_⟩
        ext i
        fin_cases i
        · rfl
        · change tailRate q/q 0=q 1
          unfold tailRate
          field_simp [(hA.trans_le h0.1).ne']
        · exact h2.symm
    rw [← he]
    exact (isCompact_Icc.prod isCompact_Icc).image_of_continuousOn hf
  let K := K₀∪{p}
  have hKD : K⊆positiveDomain := by
    rintro q (⟨h0,h2,hr⟩|h)
    · have hq0 := hA.trans_le h0.1
      have hqrate : 0<q 0*q 1 := hlo.trans_le hr.1
      exact ⟨hq0,pos_of_mul_pos_right hqrate hq0.le,h2.symm ▸ hc⟩
    · exact (show q=p from h) ▸ hp.1
  let D := {q | q∈positiveDomain ∧ q 2=p 2 ∧ q∉K}
  let E (n : ℕ) := {w | ∀ q∈D,ε≤meanGap s logDensity p n w q}
  refine ⟨K,hK0.union isCompact_singleton,hKD,Or.inr rfl,ε/2,half_pos hε,
    E,?_,fun n w hw q hq ↦ (half_lt_self hε).trans_le (hw q hq)⟩
  apply nullEvent_failure
  · intro n
    let Z (w : Ω) (i : Fin n) := s.obs i w
    let T := ⋂ q : D,{d : Fin n→ℝ | ε≤meanLL d p-meanLL d q.val}
    have hT : MeasurableSet T := (isClosed_iInter fun q : D ↦
      isClosed_le continuous_const ((GenBetaConditionalHeldLower.meanLL_continuous p).sub
        (GenBetaConditionalHeldLower.meanLL_continuous q.val))).measurableSet
    have he : E n=Z⁻¹' T := by
      ext w
      simp only [E,T,mem_setOf_eq,mem_preimage,mem_iInter,Subtype.forall]
      unfold meanGap Z
      simp_rw [meanLL_eq s]
    rw [he]
    exact (SupportDeletedDomination.data_aemeasurable s n).nullMeasurableSet_preimage hT
  · filter_upwards [s.empiricalMean_tendsto_ae measurable_exp hi,
      s.empiricalMean_tendsto_ae measurable_id (integrable_obs hp.1),
      s.empiricalMean_tendsto_ae (continuous_abs.measurable) (integrable_obs hp.1).abs,
      s.empiricalMean_tendsto_ae (continuous_logDensity p).measurable (integrable_logDensity hp hp),
      s.empiricalMean_tendsto_ae (measurable_log.comp (show Measurable (Kumar.base B) by unfold Kumar.base; fun_prop)).neg hpi] with w hm' hg' hG' hl' hP'
    let ζ := ε/(up+1)
    have hζ : 0<ζ := by dsimp [ζ]; positivity
    filter_upwards [hm'.eventually_const_lt (show m/2<m by linarith),
      hm'.eventually_lt_const (show m<2*m by linarith),
      hm'.eventually (Metric.ball_mem_nhds m hζ),hg'.eventually (Metric.ball_mem_nhds g hε),
      hG'.eventually_lt_const (show (∫ z,|z| ∂law p)<G by dsimp [G]; linarith),
      hl'.eventually_const_lt (show l-ε<l by linarith),
      hP'.eventually_lt_const (show (∫ z,-log (Kumar.base B z) ∂law p)<2*ε by linarith),
      eventually_gt_atTop (0:ℕ)] with n hm0 hm1 hm2 hg hG0 hl hP hn
    intro q hq
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    have hmean0 : m/2≤avg (fun i ↦ exp (d i)) := by rw [GenBetaConditionalHeldLower.avg_eq' s]; exact hm0.le
    have hmean1 : avg (fun i ↦ exp (d i))≤2*m := by rw [GenBetaConditionalHeldLower.avg_eq' s]; exact hm1.le
    have hmean2 : |avg (fun i ↦ exp (d i))-m|<ζ := by
      rw [GenBetaConditionalHeldLower.avg_eq' s]
      exact Metric.mem_ball.mp hm2
    have hlog : |avg d-g|<ε := by
      change |avg (fun i : Fin n ↦ id (s.obs i w))-g|<ε
      rw [GenBetaConditionalHeldLower.avg_eq' s]
      exact Metric.mem_ball.mp hg
    have habs : avg (fun i ↦ |d i|)≤G := by rw [GenBetaConditionalHeldLower.avg_eq' s]; exact hG0.le
    have hlogG : avg d≤G := by
      unfold avg
      exact div_le_div_of_nonneg_right (Finset.sum_le_sum (fun i _ ↦ le_abs_self (d i))) (Nat.cast_nonneg n) |>.trans habs
    have htruth : l-ε<meanLL d p := by rw [meanLL_eq s]; exact hl
    have hr : 0<tailRate q := mul_pos hq.1.1 hq.1.2.1
    have hq2 : q 2=c := hq.2.1
    have hmain : meanLL d q<meanLL d p-ε := by
      by_cases hlevel : l-1≤meanLL d q
      · have hrbox : tailRate q∈Icc lo up := by
          apply hbox _ hr
          have HH := mean_rate_bound hq.1 hq2 (hC q hq.1 hq2) hn d
          have H1 := mul_le_mul_of_nonneg_left hmean0 hr.le
          have H2 := mul_le_mul_of_nonneg_left habs (show 0≤1-c by linarith)
          linarith only [HH,hlevel,hlogG,H1,H2]
        have hGface := (hface _ hrbox).1
        have hEface := (hface _ hrbox).2
        have hmerr : tailRate q * |avg (fun i ↦ exp (d i))-m|≤ε := by
          have H := mul_le_mul hrbox.2 hmean2.le (abs_nonneg _) hup0.le
          refine H.trans ?_
          dsimp [ζ]
          have H' : up/(up+1)≤1 := (div_le_one₀ (by positivity)).mpr (by linarith)
          have HH := mul_le_mul_of_nonneg_right H' hε.le
          convert HH using 1 <;> ring
        have hlogerr : c * |avg d-g|≤ε := by
          exact (mul_le_mul_of_nonneg_left hlog.le hc.le).trans (by nlinarith only [mul_le_mul_of_nonneg_right ha.le hε.le])
        have hfaceG : (n:ℝ)⁻¹*(∑ i,gammaFace c (tailRate q) (d i))≤l-δ+2*ε := by
          rw [empirical_gamma hn]
          rw [mean_gamma_eq hp.1] at hGface
          have H1 := mul_le_mul_of_nonneg_left (neg_abs_le (avg (fun i ↦ exp (d i))-m)) hr.le
          have H2 := mul_le_mul_of_nonneg_left (le_abs_self (avg d-g)) hc.le
          change c*log (tailRate q)-log (Gamma c)-tailRate q*m+c*g≤l-δ at hGface
          linarith [H1,H2,hmerr,hlogerr]
        have hfaceE : (n:ℝ)⁻¹*(∑ i,exponentialFace (tailRate q) (d i))≤l-δ+2*ε := by
          rw [empirical_exponential hn]
          rw [mean_exponential_eq hp.1] at hEface
          change log (tailRate q)-tailRate q*m+g≤l-δ at hEface
          linarith [mul_le_mul_of_nonneg_left (neg_abs_le (avg (fun i ↦ exp (d i))-m)) hr.le,
            (abs_le.mp hlog.le).2,hmerr]
        have hout : q 0<A ∨ B<q 0 := by
          by_contra! hh
          exact hq.2.2 (Or.inl ⟨hh,hq2,hrbox⟩)
        rcases hout with hsmall|hlarge
        · have hshape : t≤q 1 := by
            have hh := (le_of_lt (hsmall.trans_le (min_le_left _ _)))
            have H := (le_div_iff₀ (zero_lt_one.trans_le (le_max_right t 1))).mp hh
            have H' : max t 1≤q 1 := (mul_le_mul_iff_right₀ hq.1.1).mp (by
              have hrlo : lo≤q 0*q 1 := hrbox.1
              nlinarith only [H,hrlo])
            exact (le_max_left _ _).trans H'
          have hrat := Metric.mem_ball.mp (ht _ hshape)
          rw [Real.dist_eq,sub_zero] at hrat
          have herr := mean_gamma_error hq.1 hc ha hq2 hn d
          have hsmall' : (1-c)*q 0*avg (fun i ↦ exp (d i))≤ε := by
            have hh := hsmall.le.trans (min_le_right _ _)
            have H := mul_le_mul_of_nonneg_left hmean1 (mul_nonneg (show 0≤1-c by linarith [ha]) hq.1.1.le)
            have H' := (le_div_iff₀ (show 0<2*m*(1-c) by positivity [hm,show 0<1-c by linarith])).mp hh
            exact H.trans (by nlinarith only [H'])
          have H := herr.trans (add_le_add (add_le_add hfaceG hrat.le) hsmall')
          exact H.trans_lt (by linarith only [htruth,hεδ,hε])
        · have hshape : q 1<v := by
            have hBv : 2*up/v≤B := (le_max_right _ _).trans (le_max_right _ _)
            have H := (div_le_iff₀ hv).mp hBv
            have hrup : q 0*q 1≤up := hrbox.2
            by_contra! hh
            have HH := mul_le_mul_of_nonneg_left hh hq.1.1.le
            nlinarith only [H,hrup,mul_lt_mul_of_pos_right hlarge hv,hup0,HH]
          have hrat := Metric.mem_ball.mp (hvt ⟨hq.1.2.1,hshape⟩)
          rw [Real.dist_eq,sub_zero] at hrat
          have herr := mean_exponential_error hq.1 hc ha hq2 hB hlarge.le hn d
          have hP' : avg (fun i ↦ -log (Kumar.base B (d i)))<2*ε := by
            change avg (fun i : Fin n ↦ (-log ∘ Kumar.base B) (s.obs i w))<2*ε
            rw [GenBetaConditionalHeldLower.avg_eq' s]
            exact hP
          have hM := mul_le_mul_of_nonneg_left hP'.le (show 0≤1-c by linarith)
          have hpenerr : (1-c)*avg (fun i ↦ -log (Kumar.base B (d i)))≤2*ε := hM.trans (by nlinarith only [mul_nonneg hc.le hε.le])
          have H := herr.trans (add_le_add (add_le_add hfaceE hrat.le) hpenerr)
          exact H.trans_lt (by linarith only [htruth,hεδ,hε])
      · linarith only [lt_of_not_ge hlevel,htruth,hε1]
    unfold meanGap
    rw [← meanLL_eq s,← meanLL_eq s]
    linarith only [hmain]

end Asymptotics.GenBetaConditionalHeldUpperConfine
