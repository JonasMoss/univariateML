module

public import Asymptotics.Families.GenGammaFreePowerRate
import Mathlib.Analysis.Convex.Deriv
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenGammaFreePowerBulk

theorem logGamma_diff {x : ℝ} (hx : 0<x) :
    DifferentiableAt ℝ (log ∘ Gamma) x :=
  (hasDerivAt_Gamma_of_pos hx).differentiableAt.log (Gamma_pos_of_pos hx).ne'

theorem normalizer_hasDeriv {k : ℝ} (hk : 0<1+k) :
    HasDerivAt GammaPowerLayer.normalizer (-deriv (log ∘ Gamma) (1+k)) k := by
  have h := ((logGamma_diff hk).hasDerivAt.comp k
    ((hasDerivAt_id k).const_add (1:ℝ))).neg
  change HasDerivAt (fun t : ℝ ↦ -log (Gamma (1+t))) _ _
  convert h using 1
  · funext t; simp [Function.comp_def,add_comm]
  · simp [add_comm]

theorem logGamma_deriv_bound :
    ∃ C : ℝ, 0≤C ∧ ∀ k : ℝ, 0≤k → k≤1 →
      |deriv (log ∘ Gamma) (1+k)|≤C := by
  let C := |deriv (log ∘ Gamma) 1|+|deriv (log ∘ Gamma) 2|
  have hmono := convexOn_log_Gamma.monotoneOn_deriv
    (fun _ h ↦ logGamma_diff h)
  refine ⟨C,by dsimp [C]; positivity,?_⟩
  intro k hk hk1
  have h₁ := hmono (show (1:ℝ)∈Ioi 0 by norm_num)
    (show 1+k∈Ioi 0 by simp; linarith) (show 1≤1+k by linarith)
  have h₂ := hmono (show 1+k∈Ioi 0 by simp; linarith)
    (show (2:ℝ)∈Ioi 0 by norm_num) (show 1+k≤2 by linarith)
  apply abs_le.mpr
  dsimp [C]
  constructor <;> linarith [le_abs_self (deriv (log ∘ Gamma) 2),
    neg_abs_le (deriv (log ∘ Gamma) 1),abs_nonneg (deriv (log ∘ Gamma) 1),
    abs_nonneg (deriv (log ∘ Gamma) 2)]

/-- The free rate score is particularly simple at fixed physical width
and endpoint: the edge residual does not depend on the rate. -/
theorem rate_score {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p) :
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let w := k/A
    let v := p 0-w*log k
    A⁻¹ = v-(∑ i,y i)/(n:ℝ)+w*deriv (log ∘ Gamma) (1+k) := by
  intro k A w v
  have hσ : 0<p 1 := hp
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hw : 0<w := div_pos hk hA
  have hkw : A*w=k := by dsimp [w]; field_simp
  let f (z : ℝ) := ∑ i : Fin n, (log z+z*(y i-v)+GammaPowerLayer.normalizer (z*w)
    -exp ((y i-v)/w))
  have hFit : IsMaxOn f (Ioi 0) A := by
    intro z (hz : 0<z)
    have h := hfit (hpos (GenGammaFreePowerRate.fromKernel (z*w) z v)
      (GenGammaFreePowerRate.fromKernel_domain (mul_pos hz hw) hz)
      (by change 0<1/sqrt (z*w); positivity))
    change (∑ i,GenGamma.logDensity (y i) (GenGammaFreePowerRate.fromKernel (z*w) z v))≤
      ∑ i,GenGamma.logDensity (y i) p at h
    simp_rw [GenGammaFreePowerRate.fromKernel_logDensity (mul_pos hz hw) hz,
      GenGammaFreePowerRate.toKernel hp hQ] at h
    have he (t : ℝ) (ht : 0<t) (u : ℝ) :
        GammaPowerLayer.kernel (t*w) (t/(t*w)) v u =
        log t+t*(u-v)+GammaPowerLayer.normalizer (t*w)-exp ((u-v)/w) := by
      unfold GammaPowerLayer.kernel
      rw [show t/(t*w)=1/w by field_simp,
        show t*w*(1/w)=t by field_simp]
      congr 2 <;> ring
    change (∑ i, GammaPowerLayer.kernel (z*w) (z/(z*w)) v (y i)) ≤
      ∑ i, GammaPowerLayer.kernel k (A/k) v (y i) at h
    rw [← hkw] at h
    change f z≤f A
    simpa only [he z hz,he A hA,f] using h
  have hD (i : Fin n) : HasDerivAt
      (fun z ↦ log z+z*(y i-v)+GammaPowerLayer.normalizer (z*w)-exp ((y i-v)/w))
      (A⁻¹+(y i-v)+(-deriv (log ∘ Gamma) (1+k))*w) A := by
    have hg := normalizer_hasDeriv (k:=A*w) (by rw [hkw]; positivity)
    have hd := ((hasDerivAt_log hA.ne').add ((hasDerivAt_id A).mul_const (y i-v))).add
      (hg.comp A ((hasDerivAt_id A).mul_const w))
    simpa [hkw,Function.comp_def] using hd.sub_const (exp ((y i-v)/w))
  have hs := (hFit.isLocalMax (Ioi_mem_nhds hA)).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hD i))
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hs
  have hnR : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  apply (mul_left_cancel₀ hnR)
  calc
    _ = (n:ℝ)*A⁻¹ := rfl
    _ = (n:ℝ)*(v-(∑ i,y i)/(n:ℝ)+w*deriv (log ∘ Gamma) (1+k)) := by
      rw [mul_add,mul_sub]
      rw [show (n:ℝ)*((∑ i,y i)/(n:ℝ))=∑ i,y i by field_simp]
      linarith only [hs]


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The fitted rate differs from the fixed-endpoint sharp estimate by
only O_P(1/n), even with a fitted endpoint and width. -/
theorem bulk_difference_rate {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s GenGammaFreePowerRate.criterion D m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*
      (GenGammaFreePowerRate.bulkRate (m.estimate n ω)-(empiricalMean s id n ω)⁻¹)) := by
  let := isProbabilityMeasure_expMeasure ha
  obtain ⟨hWidth,hEnd,_⟩ := GenGammaFreePowerRate.joint_rates_on ha s hD hpos m hm
  have hOracle := boundedInProbability_of_limit (Threshold.fixed_exponential_rate_limit ha s)
  obtain ⟨C,hC,hbound⟩ := logGamma_deriv_bound
  obtain ⟨G,hG,hnear⟩ := GenGammaFreePowerConfine.free_competitors_near ha s a 2 ha (by norm_num)
  let F (n : ℕ) : Set Ω := {ω | m.estimate n ω∈D ∧
    IsMaxOn (sampleLogLikelihood s GenGammaFreePowerRate.criterion n ω) D (m.estimate n ω)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  obtain ⟨Ge,hGe,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let H (n : ℕ) := G n∩F n∩Ge n
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG hF) hGe
  intro η hη
  have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨Rw,hRw,hW⟩ := hWidth (η/4) hη4
  obtain ⟨Rv,hRv,hV⟩ := hEnd (η/4) hη4
  obtain ⟨Ra,hRa,hA⟩ := hOracle (η/4) hη4
  let R := 4*a^2*(Rv+Rw*C)
  refine ⟨R,by dsimp [R]; positivity,?_⟩
  have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [eventually_gt_atTop (0:ℕ),hH.eventually (Iio_mem_nhds hη4),
    hW,hV,hA,hsqrt.eventually (eventually_gt_atTop (2*Ra/a))] with n hn hHn hWn hVn hAn hnlarge
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  let Bw : Set Ω := {ω | Rw<‖(n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2)‖}
  let Bv : Set Ω := {ω | Rv<‖(n:ℝ)*GenGammaFreePowerRate.physicalEndpoint (m.estimate n ω)‖}
  let Ba : Set Ω := {ω | Ra<‖rootNError (fun n ω ↦ (empiricalMean s id n ω)⁻¹) a n ω‖}
  have hsub : {ω | R<‖(n:ℝ)*(GenGammaFreePowerRate.bulkRate (m.estimate n ω)-
    (empiricalMean s id n ω)⁻¹)‖} ⊆ (H n)ᶜ∪Bw∪Bv∪Ba := by
    intro ω hω
    by_contra! hnot
    have hωH : ω∈H n := by by_contra hnH; exact hnot (Or.inl (Or.inl (Or.inl hnH)))
    have hwbad : ω∉Bw := fun h ↦ hnot (Or.inl (Or.inl (Or.inr h)))
    have hvbad : ω∉Bv := fun h ↦ hnot (Or.inl (Or.inr h))
    have habad : ω∉Ba := fun h ↦ hnot (Or.inr h)
    let p := m.estimate n ω
    have hp : p∈GenGamma.domain := hD hωH.1.2.1
    let y : Fin n → ℝ := fun i ↦ -s.obs i ω
    have hy (i : Fin n) : y i≤0 := neg_nonpos.mpr ((hobs n ω hωH.2).1 i).le
    have hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p := by
      intro q hq
      have h := hωH.1.2.2 hq
      simpa only [sampleLogLikelihood_eq_fin,finLogLikelihood,GenGammaFreePowerRate.criterion,y] using h
    have htrue := GenGammaFreePowerRate.dominates_sharp y hpos hfit ha hy
    simp only [sub_zero,y,mul_neg,← sub_eq_add_neg] at htrue
    have hne := hnear n ω hn hωH.1.1 p hp htrue
    have hQ : 0<p 2 := by linarith [hne.1]
    have hσ : 0<p 1 := hp
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let w := k/A
    let v := p 0-w*log k
    have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
    have hk1 : k≤1 := by
      apply (div_le_iff₀ (sq_pos_of_pos hQ)).mpr
      dsimp [k]
      nlinarith [hne.1]
    have hApos : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
    have hAhi : A≤2*a := by linarith [(abs_lt.mp hne.2.2).2]
    have hw : 0<w := div_pos hk hApos
    have hew : w=p 1/p 2 := by dsimp [w,k,A]; field_simp
    have hwbd : (n:ℝ)*w≤Rw := by
      have H : ‖(n:ℝ)*(p 1/p 2)‖≤Rw := le_of_not_gt hwbad
      rw [← hew,Real.norm_eq_abs,abs_of_pos (mul_pos hnR hw)] at H
      exact H
    have hvbd : (n:ℝ)*|v|≤Rv := by
      have H : ‖(n:ℝ)*GenGammaFreePowerRate.physicalEndpoint p‖≤Rv := le_of_not_gt hvbad
      change ‖(n:ℝ)*(p 0-(p 1/p 2)*log k)‖≤Rv at H
      rw [← hew,Real.norm_eq_abs,abs_mul,abs_of_pos hnR] at H
      exact H
    let A₀ := (empiricalMean s id n ω)⁻¹
    have hA₀near : |A₀-a|<a/2 := by
      have H : ‖rootNError (fun n ω ↦ (empiricalMean s id n ω)⁻¹) a n ω‖≤Ra := le_of_not_gt habad
      change ‖sqrt (n:ℝ) • (A₀-a)‖≤Ra at H
      rw [smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_pos hs] at H
      have H' := (div_lt_iff₀ ha).mp hnlarge
      change 2*Ra < sqrt (n:ℝ)*a at H'
      by_contra! h
      nlinarith only [H,H',mul_le_mul_of_nonneg_left h hs.le]
    have hA₀pos : 0<A₀ := by linarith [(abs_lt.mp hA₀near).1]
    have hA₀hi : A₀≤2*a := by linarith [(abs_lt.mp hA₀near).2]
    have hMean : -(∑ i,y i)/(n:ℝ)=empiricalMean s id n ω := by
      unfold empiricalMean
      rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul,← div_eq_inv_mul]
      simp [y,Finset.sum_neg_distrib]
    have hscore := rate_score hn y hp hQ hpos hfit
    change A⁻¹=v-(∑ i,y i)/(n:ℝ)+w*deriv (log ∘ Gamma) (1+k) at hscore
    rw [neg_div] at hMean
    have hdiff : A⁻¹-A₀⁻¹=v+w*deriv (log ∘ Gamma) (1+k) := by
      dsimp [A₀]
      rw [inv_inv]
      linarith only [hscore,hMean]
    have hb := hbound k hk.le hk1
    have hInv : (n:ℝ)*|A⁻¹-A₀⁻¹|≤Rv+Rw*C := by
      rw [hdiff]
      have H := abs_add_le v (w*deriv (log ∘ Gamma) (1+k))
      rw [abs_mul,abs_of_pos hw] at H
      nlinarith only [mul_le_mul_of_nonneg_left H hnR.le,hvbd,
        mul_le_mul_of_nonneg_left hb (mul_pos hnR hw).le,
        mul_le_mul_of_nonneg_right hwbd hC]
    have hId : A-A₀= -(A⁻¹-A₀⁻¹)*(A*A₀) := by
      field_simp [hApos.ne',hA₀pos.ne']; ring
    have hAA : A*A₀≤4*a^2 := by
      calc
        _ ≤ (2*a)*(2*a) := mul_le_mul hAhi hA₀hi hA₀pos.le (by positivity)
        _ = _ := by ring
    have HH : ‖(n:ℝ)*(A-A₀)‖≤R := by
      rw [Real.norm_eq_abs,abs_mul,abs_of_pos hnR,hId,abs_mul,abs_neg,abs_of_pos (mul_pos hApos hA₀pos)]
      dsimp [R]
      calc
        _ = ((n:ℝ)*|A⁻¹-A₀⁻¹|)*(A*A₀) := by ring
        _ ≤ (Rv+Rw*C)*(4*a^2) := mul_le_mul hInv hAA (by positivity) (by positivity)
        _ = _ := by ring
    exact (not_lt_of_ge HH) hω
  calc
    _≤P ((H n)ᶜ∪Bw∪Bv∪Ba) := measure_mono hsub
    _≤P ((H n)ᶜ∪Bw∪Bv)+P Ba := measure_union_le _ _
    _≤P ((H n)ᶜ∪Bw)+P Bv+P Ba := add_le_add (measure_union_le _ _) le_rfl
    _≤P (H n)ᶜ+P Bw+P Bv+P Ba := add_le_add (add_le_add (measure_union_le _ _) le_rfl) le_rfl
    _<η/4+η/4+η/4+η/4 := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hHn hWn) hVn) hAn
    _=η := by
      rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,
        show η+η+η+η=η*(4:ℝ≥0∞) by rw [show (4:ℝ≥0∞)=1+1+1+1 by norm_num]; simp [mul_add]]
      exact ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)


/-- The Gaussian bulk limit at the all-free boundary. -/
theorem bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s GenGammaFreePowerRate.criterion D m) :
    TendstoInDistribution (rootNError (fun n ω ↦ GenGammaFreePowerRate.bulkRate (m.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (Threshold.fixed_exponential_rate_limit ha s)
  · intro n
    have hm₁ : Measurable (fun ω ↦ m.estimate n ω 1) :=
      (PiLp.continuous_apply 2 _ 1).measurable.comp (m.measurable_estimate n)
    have hm₂ : Measurable (fun ω ↦ m.estimate n ω 2) :=
      (PiLp.continuous_apply 2 _ 2).measurable.comp (m.measurable_estimate n)
    exact (((measurable_const.div (hm₁.mul hm₂)).sub_const a).const_smul (sqrt (n:ℝ))).aemeasurable
  have hb := bulk_difference_rate ha s hD hpos m hm
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := hb η hη
  have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hsqrt.eventually (eventually_gt_atTop (R/ε))]
    with n hRn hn hlarge
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  apply (measure_mono ?_).trans_lt hRn
  intro ω hw
  let A := GenGammaFreePowerRate.bulkRate (m.estimate n ω)
  let A₀ := (empiricalMean s id n ω)⁻¹
  change ε≤‖sqrt (n:ℝ) • (A-a)-sqrt (n:ℝ) • (A₀-a)-0‖ at hw
  rw [smul_eq_mul,smul_eq_mul,sub_zero,show sqrt (n:ℝ)*(A-a)-sqrt (n:ℝ)*(A₀-a)
    =sqrt (n:ℝ)*(A-A₀) by ring,Real.norm_eq_abs,abs_mul,abs_of_pos hs] at hw
  change R<‖(n:ℝ)*(A-A₀)‖
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos hnR]
  have hlarge' := (div_lt_iff₀ hε).mp (show R/ε<sqrt (n:ℝ) from hlarge)
  have H := mul_le_mul_of_nonneg_left hw hs.le
  rw [← mul_assoc,show sqrt (n:ℝ)*sqrt (n:ℝ)=(n:ℝ) by rw [← sq,sq_sqrt hnR.le]] at H
  linarith only [hlarge',H]


/-- Mapping the finite maximizer does not require a new consistency
argument when the range is the exact positive signed chart. -/
def mappedEstimator (T : GenGamma.Parameter → GenGamma.Parameter) (hT : Measurable T)
    (m : EstimatorSequence Ω GenGamma.Parameter) : EstimatorSequence Ω GenGamma.Parameter :=
  ⟨fun n ↦ T ∘ m.estimate n,fun n ↦ hT.comp (m.measurable_estimate n)⟩

theorem mapped_max {a : ℝ} (s : IIDSample P (expMeasure a))
    (L : ℝ → GenGamma.Parameter → ℝ) (E D : Set GenGamma.Parameter)
    (T : GenGamma.Parameter → GenGamma.Parameter) (hT : Measurable T)
    (himage : T '' E=D)
    (heq : ∀ p∈E,∀ d,L d p=GenGammaFreePowerRate.criterion d (T p))
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s L E m) :
    MaximizesInProbability s GenGammaFreePowerRate.criterion D (mappedEstimator T hT m) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw
  change ¬(m.estimate n ω∈E ∧ IsMaxOn (sampleLogLikelihood s L n ω) E (m.estimate n ω))
  intro h
  apply hw
  refine ⟨?_,?_⟩
  · rw [← himage]
    exact ⟨m.estimate n ω,h.1,rfl⟩
  · intro q hq
    rw [← himage] at hq
    obtain ⟨p,hp,rfl⟩ := hq
    have hh := h.2 hp
    change (∑ i∈Finset.range n,L (s.obs i ω) p)≤
      ∑ i∈Finset.range n,L (s.obs i ω) (m.estimate n ω) at hh
    simp_rw [heq p hp,heq _ h.1] at hh
    exact hh

def signedNormalize (μ ε : ℝ) (p : GenGamma.Parameter) : GenGamma.Parameter :=
    WithLp.toLp 2 ![ε*(p 0-μ),p 1,ε*p 2]

def signedDenormalize (μ ε : ℝ) (p : GenGamma.Parameter) : GenGamma.Parameter :=
    WithLp.toLp 2 ![μ+ε*p 0,p 1,ε*p 2]

theorem signedNormalize_measurable (μ ε : ℝ) : Measurable (signedNormalize μ ε) := by
  unfold signedNormalize
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> fun_prop

theorem signedNormalize_image (μ ε : ℝ) (hε : ε=1 ∨ ε= -1) :
    signedNormalize μ ε '' GenGamma.domain = GenGamma.domain := by
  ext p
  constructor
  · rintro ⟨q,hq,rfl⟩
    exact hq
  · intro hp
    refine ⟨signedDenormalize μ ε p,hp,?_⟩
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · change ε*((μ+ε*p 0)-μ)=p 0
      rcases hε with rfl | rfl <;> ring
    · rfl
    · change ε*(ε*p 2)=p 2
      rcases hε with rfl | rfl <;> ring

theorem signedNormalize_logDensity (μ ε d : ℝ) (hε : ε=1 ∨ ε= -1)
    (p : GenGamma.Parameter) :
    GenGamma.logDensity (μ-ε*d) p =
      GenGammaFreePowerRate.criterion d (signedNormalize μ ε p) := by
  unfold GenGammaFreePowerRate.criterion GenGamma.logDensity
  change UnivariateML.GenGammaTwoPoint.logDensity (p 0) (p 1) (p 2) (μ-ε*d)=
    UnivariateML.GenGammaTwoPoint.logDensity (ε*(p 0-μ)) (p 1) (ε*p 2) (-d)
  rcases hε with rfl | rfl
  · rw [one_mul,one_mul]
    unfold UnivariateML.GenGammaTwoPoint.logDensity
    rw [show -d-(p 0-μ)=μ-d-p 0 by ring]
    simp only [one_mul]
  · unfold UnivariateML.GenGammaTwoPoint.logDensity
    simp only [neg_one_mul,neg_eq_zero,abs_neg,neg_sq]
    rw [show μ-(-d)-p 0= -(-d- -(p 0-μ)) by ring]
    by_cases hq : p 2=0
    · simp [hq]; ring
    · simp [hq,neg_div,neg_mul,mul_neg]; ring_nf

/-- Both signed generalized gamma faces, at arbitrary nominal truth
location, now have the normalized physical coordinate rates and CLT. -/
theorem signed_rates_and_bulk {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (μ ε : ℝ) (hε : ε=1 ∨ ε= -1) (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s (fun d p ↦ GenGamma.logDensity (μ-ε*d) p) GenGamma.domain m) :
    let q := mappedEstimator (signedNormalize μ ε) (signedNormalize_measurable μ ε) m
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(q.estimate n ω 1/q.estimate n ω 2)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*GenGammaFreePowerRate.physicalEndpoint (q.estimate n ω)) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ GenGammaFreePowerRate.bulkRate (q.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  intro q
  have hm' : MaximizesInProbability s GenGammaFreePowerRate.criterion GenGamma.domain q :=
    mapped_max s _ _ _ _ _ (signedNormalize_image μ ε hε)
      (fun p _ d ↦ signedNormalize_logDensity μ ε d hε p) m hm
  obtain ⟨hW,hV,_⟩ := GenGammaFreePowerRate.joint_rates_on ha s subset_rfl (fun _ hp _ ↦ hp) q hm'
  exact ⟨hW,hV,bulk_limit ha s subset_rfl (fun _ hp _ ↦ hp) q hm'⟩


def positiveDomain : Set GenGamma.Parameter := {p∈GenGamma.domain | 0<p 2}

theorem chart_measurable : Measurable TrGamma.chart := by
  unfold TrGamma.chart
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i <;> fun_prop

theorem chart_image : TrGamma.chart '' TrGamma.domain=positiveDomain := by
  ext q
  constructor
  · rintro ⟨p,hp,rfl⟩
    exact ⟨TrGamma.chart_mem hp,by change 0<1/sqrt (p 0); have := hp.1; positivity⟩
  · intro hq
    have hσ : 0<q 1 := hq.1
    have hQ : 0<q 2 := hq.2
    let k := 1/(q 2)^2
    let b := q 2/q 1
    let v := q 0-log k/b
    have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
    have hb : 0<b := div_pos hQ hσ
    let p : TrGamma.Parameter := WithLp.toLp 2 ![k,b,exp v]
    have hp : p∈TrGamma.domain := ⟨hk,hb,exp_pos _⟩
    refine ⟨p,hp,?_⟩
    have hs : sqrt k=(q 2)⁻¹ := by
      unfold k
      rw [one_div,sqrt_inv,sqrt_sq_eq_abs,abs_of_pos hQ]
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · change log (exp v)+log k/b=q 0
      rw [log_exp]
      dsimp [v]; ring
    · change 1/(b*sqrt k)=q 1
      rw [hs]; dsimp [b]; field_simp
    · change 1/sqrt k=q 2
      rw [hs,one_div,inv_inv]

theorem positive_translate_image (μ : ℝ) :
    signedNormalize μ 1 '' positiveDomain = positiveDomain := by
  ext p
  constructor
  · rintro ⟨q,hq,rfl⟩
    exact ⟨hq.1,by change 0<1*q 2; simpa using hq.2⟩
  · intro hp
    refine ⟨signedDenormalize μ 1 p,⟨hp.1,?_⟩,?_⟩
    · change 0<1*p 2
      simpa using hp.2
    · apply WithLp.ofLp_injective
      funext i
      fin_cases i
      · change 1*((μ+1*p 0)-μ)=p 0
        ring
      · rfl
      · change 1*(1*p 2)=p 2
        ring

theorem flip_image : InvTrGamma.flip '' TrGamma.domain=TrGamma.domain := by
  ext p
  constructor
  · rintro ⟨q,hq,rfl⟩
    exact InvTrGamma.flip_mem hq
  · intro hp
    exact ⟨InvTrGamma.flip p,InvTrGamma.flip_mem hp,InvTrGamma.flip_flip p⟩

noncomputable def physicalNormalize (inverse : Bool) (s₀ : ℝ) (p : TrGamma.Parameter) : GenGamma.Parameter :=
  if inverse then signedNormalize (-log s₀) 1 (TrGamma.chart (InvTrGamma.flip p))
  else signedNormalize (log s₀) 1 (TrGamma.chart p)

noncomputable def physicalLog (inverse : Bool) (s₀ d : ℝ) (p : TrGamma.Parameter) :=
  if inverse then InvTrGamma.logDensity (log s₀+d) p
  else TrGamma.logDensity (log s₀-d) p

theorem physicalNormalize_measurable (inverse : Bool) (s₀ : ℝ) :
    Measurable (physicalNormalize inverse s₀) := by
  cases inverse
  · exact (signedNormalize_measurable _ _).comp chart_measurable
  · exact ((signedNormalize_measurable _ _).comp chart_measurable).comp InvTrGamma.measurable_flip

theorem physicalNormalize_image (inverse : Bool) (s₀ : ℝ) :
    physicalNormalize inverse s₀ '' TrGamma.domain=positiveDomain := by
  cases inverse
  · change ((signedNormalize (log s₀) 1) ∘ TrGamma.chart) '' TrGamma.domain=_
    rw [Set.image_comp,chart_image,positive_translate_image]
  · change (((signedNormalize (-log s₀) 1) ∘ TrGamma.chart) ∘ InvTrGamma.flip) '' TrGamma.domain=_
    rw [Set.image_comp,flip_image,Set.image_comp,chart_image,positive_translate_image]

theorem physicalNormalize_logDensity (inverse : Bool) (s₀ d : ℝ) {p : TrGamma.Parameter}
    (hp : p∈TrGamma.domain) :
    physicalLog inverse s₀ d p=GenGammaFreePowerRate.criterion d (physicalNormalize inverse s₀ p) := by
  cases inverse
  · change TrGamma.logDensity (log s₀-d) p=_
    rw [TrGamma.logDensity_eq_chart hp]
    simpa only [physicalNormalize,Bool.false_eq_true,if_false,one_mul] using
      signedNormalize_logDensity (log s₀) 1 d (Or.inl rfl) (TrGamma.chart p)
  · change InvTrGamma.logDensity (log s₀+d) p=_
    rw [InvTrGamma.logDensity_eq_flip,TrGamma.logDensity_eq_chart (InvTrGamma.flip_mem hp)]
    rw [show -(log s₀+d)= -log s₀-1*d by ring]
    exact signedNormalize_logDensity (-log s₀) 1 d (Or.inl rfl) (TrGamma.chart (InvTrGamma.flip p))

/-- Check the actual reported coordinates in the normalized chart. -/
theorem physical_coordinates (inverse : Bool) (s₀ : ℝ) {p : TrGamma.Parameter}
    (hp : p∈TrGamma.domain) :
    let q := physicalNormalize inverse s₀ p
    q 1/q 2=(p 1)⁻¹ ∧
    GenGammaFreePowerRate.bulkRate q=p 0*p 1 ∧
    GenGammaFreePowerRate.physicalEndpoint q=(if inverse then -(log (p 2)-log s₀) else log (p 2)-log s₀) := by
  intro q
  have hk : 0<p 0 := hp.1
  have hb : 0<p 1 := hp.2.1
  have hs : 0<sqrt (p 0) := sqrt_pos.mpr hk
  have hQ : q 2=1/sqrt (p 0) := by cases inverse <;> change 1*(1/sqrt (p 0))=_ <;> ring
  have hσ : q 1=1/(p 1*sqrt (p 0)) := by cases inverse <;> rfl
  have hw : q 1/q 2=(p 1)⁻¹ := by rw [hσ,hQ]; field_simp
  refine ⟨hw,?_,?_⟩
  · unfold GenGammaFreePowerRate.bulkRate
    rw [hσ,hQ]
    field_simp
    exact sq_sqrt hk.le
  · unfold GenGammaFreePowerRate.physicalEndpoint
    rw [hw,hQ,show 1/(1/sqrt (p 0))^2=p 0 by rw [div_pow,one_pow,sq_sqrt hk.le,one_div_one_div]]
    cases inverse
    · change 1*(log (p 2)+log (p 0)/p 1-log s₀)-(p 1)⁻¹*log (p 0)=log (p 2)-log s₀
      ring
    · change 1*(log ((p 2)⁻¹)+log (p 0)/p 1-(-log s₀))-(p 1)⁻¹*log (p 0)=-(log (p 2)-log s₀)
      rw [log_inv]
      ring

theorem physical_rates_and_bulk {a s₀ : ℝ} (ha : 0<a) (inverse : Bool)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω TrGamma.Parameter)
    (hm : MaximizesInProbability s (physicalLog inverse s₀) TrGamma.domain m) :
    let q := mappedEstimator (physicalNormalize inverse s₀) (physicalNormalize_measurable inverse s₀) m
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(q.estimate n ω 1/q.estimate n ω 2)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*GenGammaFreePowerRate.physicalEndpoint (q.estimate n ω)) ∧
    TendstoInDistribution (rootNError (fun n ω ↦ GenGammaFreePowerRate.bulkRate (q.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  intro q
  have hm' : MaximizesInProbability s GenGammaFreePowerRate.criterion positiveDomain q :=
    mapped_max s _ _ _ _ _ (physicalNormalize_image inverse s₀)
      (fun p hp d ↦ physicalNormalize_logDensity inverse s₀ d hp) m hm
  have hD : positiveDomain⊆GenGamma.domain := fun _ hp ↦ hp.1
  have hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈positiveDomain := fun _ hp hq ↦ ⟨hp,hq⟩
  obtain ⟨hW,hV,_⟩ := GenGammaFreePowerRate.joint_rates_on ha s hD hpos q hm'
  exact ⟨hW,hV,bulk_limit ha s hD hpos q hm'⟩

end Asymptotics.GenGammaFreePowerBulk
