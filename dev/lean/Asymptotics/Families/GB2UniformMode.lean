module

public import Asymptotics.Families.GB2PowerConfine
public import Asymptotics.Families.GB2DoubleParetoEnvelope
public import Asymptotics.Families.BurrSeamConfine
import all Asymptotics.Families.BurrSeamConfine
import all UnivariateML.Family.GBTGB2
import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GB2
noncomputable section

/-- The mode in the log-observation chart. -/
def logMode (q : Parameter) : ℝ :=
  log (q 3)+log (q 1/q 2)/q 0

/-- Uniform peak and mode confinement from a lower bound on the mean
absolute deviation, not a single data pair whose weight vanishes with n. -/
theorem uniform_mode_bound {c d : ℝ} (hd : 0<d) :
    ∃ B M : ℝ, ∀ {n : ℕ} (y : Fin n → ℝ) (_hn : 0<n)
      (q : Parameter), q∈domain →
      (∀ m : ℝ, d*(1+|m|) ≤ (∑ i, |y i-m|)/n) →
      c ≤ (∑ i, logDensity (y i) q)/n →
      exp c ≤ exp (logDensity (logMode q) q) ∧
      exp (logDensity (logMode q) q) ≤ B ∧ |logMode q|≤M := by
  let R (H : ℝ) := exp 1*((1-c)/H+log H/H)
  have hlog : Tendsto (fun H : ℝ ↦ log H/H) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hR : Tendsto R atTop (𝓝 0) := by
    simpa [R,div_eq_mul_inv] using
      (((tendsto_inv_atTop_zero.const_mul (1-c)).add hlog).const_mul (exp 1))
  obtain ⟨B₀,hB₀⟩ := eventually_atTop.mp (hR.eventually (Iio_mem_nhds hd))
  let B := max B₀ (exp c)
  have hB : 0<B := (exp_pos c).trans_le (le_max_right _ _)
  refine ⟨B, exp 1*(1+log B-c)/(exp c*d), ?_⟩
  intro n y hn q hq hdev hc
  let f : ℝ→ℝ := fun y ↦ logDensity y q
  let m := logMode q
  let H := exp (f m)
  have hH : 0<H := exp_pos _
  have hmode : ∀ x, f x≤f m :=
    UnivariateML.GBTGB2.mode_max _ hq.1 hq.2.1 hq.2.2.1
  have hconc : ConcaveOn ℝ univ f :=
    UnivariateML.GBTGB2.logDensity_concave _ hq.1 hq.2.1 hq.2.2.1
  have hnorm := UnivariateML.GBTGB2.density_normalized (log (q 3)) hq.1 hq.2.1 hq.2.2.1
  have hn' : (0:ℝ)<n := by exact_mod_cast hn
  have hm : c≤f m := by
    have h := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hmode (y i))
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
    exact (mul_le_mul_iff_right₀ hn').mp (by
      simpa only [mul_comm] using ((le_div_iff₀ hn').mp hc).trans h)
  have hcl : exp c≤H := exp_le_exp.mpr hm
  have hh (i : Fin n) : H*|y i-m|≤exp 1*(1+(f m-f (y i))) :=
    UnivariateML.GBTLogConcave.peak_mul_distance_le hconc (hmode _) hnorm.1 hnorm.2
  have hs := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hh i)
  simp only [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_sub_distrib,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hs
  have hz : H*(d*(1+|m|))≤exp 1*(1+log H-c) := by
    rw [show log H=f m from log_exp _]
    have hsum := (le_div_iff₀ hn').mp (hdev m)
    have ht : H*(d*(1+|m|)*(n:ℝ))≤H*(∑ i,|y i-m|) :=
      mul_le_mul_of_nonneg_left hsum hH.le
    have hc' := mul_le_mul_of_nonneg_left ((le_div_iff₀ hn').mp hc) (exp_pos 1).le
    have he : H*(d*(1+|m|))*(n:ℝ)≤(exp 1*(1+f m-c))*(n:ℝ) := by
      change exp 1*(c*(n:ℝ))≤exp 1*(∑ i, f (y i)) at hc'
      calc
        _ = H*(d*(1+|m|)*(n:ℝ)) := by ring
        _ ≤ _ := ht
        _ ≤ _ := hs
        _ ≤ _ := by nlinarith only [hc']
    exact (mul_le_mul_iff_left₀ hn').mp he
  have hpeak : H≤B := by
    by_contra! hb
    have hRlt : R H<d := hB₀ H ((le_max_left _ _).trans hb.le)
    have hsmall : H*d≤H*(d*(1+|m|)) :=
      mul_le_mul_of_nonneg_left (by nlinarith only [mul_nonneg hd.le (abs_nonneg m)]) hH.le
    have h : d≤exp 1*(1+log H-c)/H :=
      (le_div_iff₀ hH).mpr (by simpa only [mul_comm d H] using hsmall.trans hz)
    have he : R H=exp 1*(1+log H-c)/H := by dsimp [R]; ring
    exact hRlt.not_ge (he ▸ h)
  refine ⟨hcl,hpeak,?_⟩
  have hr : exp c*d*|m|≤H*(d*(1+|m|)) := by
    calc
      _ ≤ H*d*|m| := by gcongr
      _ ≤ _ := by nlinarith only [mul_nonneg hH.le hd.le]
  apply (le_div_iff₀ (mul_pos (exp_pos c) hd)).mpr
  rw [mul_comm |m|]
  exact (hr.trans hz).trans (by gcongr)

theorem interval_positive {p : Parameter} (_hp : p∈domain) {a b : ℝ} (hab : a<b) :
    0<law p (Ioo a b) := by
  by_contra! h
  have hz : law p (Ioo a b)=0 := le_antisymm h bot_le
  have hvol := GB2LogLaw.law_volume_ac (log (p 3)) (p 0) (p 1) (p 2) hz
  rw [Real.volume_Ioo] at hvol
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hvol

theorem empirical_mode_bound {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (c : ℝ) :
    ∃ B M : ℝ, ∃ G : ℕ→Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈domain,
        c≤empiricalMean sample (fun y ↦ logDensity y q) n w →
        exp c≤exp (logDensity (logMode q) q) ∧
        exp (logDensity (logMode q) q)≤B ∧ |logMode q|≤M := by
  let := law_isProbabilityMeasure hp
  have hPos (a b : ℝ) (hab : a<b) : 0<law p (Ioo a b) := interval_positive hp hab
  obtain ⟨η₁,hη₁,hG₁⟩ := BurrSeamConfine.window_event sample hPos
    (show (-2:ℝ)< -1 by norm_num)
  obtain ⟨η₂,hη₂,hG₂⟩ := BurrSeamConfine.window_event sample hPos
    (show (1:ℝ)<2 by norm_num)
  let G (n : ℕ) := BurrSeamConfine.windowEvent sample (-2) (-1) η₁ n ∩
    BurrSeamConfine.windowEvent sample 1 2 η₂ n
  obtain ⟨B,M,hB⟩ := uniform_mode_bound (c:=c) (lt_min hη₁ hη₂)
  refine ⟨B,M,G,BurrSeamConfine.intersect_event hG₁ hG₂,?_⟩
  intro n w hw
  refine ⟨hw.1.1, fun q hq hc ↦ ?_⟩
  let y (i : Fin n) := sample.obs i.val w
  apply hB y hw.1.1 q hq
  · intro m
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ |sample.obs i w-m|) n]
    have h := BurrSeamConfine.mean_abs_lower sample hw.1 hw.2 m
    simpa [empiricalMean,smul_eq_mul,div_eq_inv_mul] using h
  · rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ logDensity (sample.obs i w) q) n]
    simpa [empiricalMean,smul_eq_mul,div_eq_inv_mul] using hc


theorem logDensity_deriv_mode_shift {p : Parameter} (hp : p∈domain) (z : ℝ) :
    deriv (fun y ↦ logDensity y p) (logMode p+z)=
      -(p 0*p 1)*(p 0*p 2)*(exp (p 0*z)-1)/
        (p 0*p 2+(p 0*p 1)*exp (p 0*z)) := by
  let a := p 0
  let b := p 1
  let c := p 2
  let v := log (p 3)
  have ha : 0<a := hp.1
  have hb : 0<b := hp.2.1
  have hc : 0<c := hp.2.2.1
  have he : a*(logMode p+z-v)=log (b/c)+a*z := by
    unfold logMode
    change a*(v+log (b/c)/a+z-v)=_
    field_simp [ha.ne']
    ring
  change deriv (GB2LogLaw.logDensity v a b c) (logMode p+z)=_
  rw [(UnivariateML.GBTGB2.logDensity_deriv v a b c _).deriv,he,sigmoid_def,neg_add,
    exp_add,← log_inv,exp_log (inv_pos.mpr (div_pos hb hc)),exp_neg]
  have hE : 0<exp (a*z) := exp_pos _
  change a*(b-(b+c)*(1+(b/c)⁻¹*(exp (a*z))⁻¹)⁻¹)=
    -(a*b)*(a*c)*(exp (a*z)-1)/(a*c+(a*b)*exp (a*z))
  field_simp [ha.ne',hb.ne',hc.ne',hE.ne',
    show a*c+a*b*exp (a*z)≠0 by positivity]
  ring

/-- Quantitative slope blow-up on either side of the mode in every
mixed large-power escape. -/
theorem right_slope_lower {P Q E : ℝ} (hP : 0<P) (hQ : 0<Q) (hE : 2≤E) :
    min Q (P*E)/4≤ P*Q*(E-1)/(Q+P*E) := by
  have hE' : 0<E := by linarith
  have hd : 0<Q+P*E := by positivity
  apply (le_div_iff₀ hd).mpr
  rcases le_total Q (P*E) with h|h
  · rw [min_eq_left h]
    have h1 := mul_le_mul_of_nonneg_left h hQ.le
    have h2 := mul_le_mul_of_nonneg_left (show E/2≤E-1 by linarith) (mul_pos hP hQ).le
    nlinarith
  · rw [min_eq_right h]
    have h1 := mul_le_mul_of_nonneg_left h (mul_pos hP hE').le
    have h2 := mul_le_mul_of_nonneg_left (show E/2≤E-1 by linarith) (mul_pos hP hQ).le
    nlinarith

theorem right_slope {p : Parameter} (hp : p∈domain) {K : ℝ}
    (ha : 2≤exp (p 0)) (hP : 4*K≤p 0*p 1*exp (p 0)) (hQ : 4*K≤p 0*p 2) :
    deriv (fun y ↦ logDensity y p) (logMode p+1)≤ -K := by
  rw [logDensity_deriv_mode_shift hp, mul_one]
  have h := right_slope_lower (mul_pos hp.1 hp.2.1) (mul_pos hp.1 hp.2.2.1) ha
  have hk := le_min hQ hP
  rw [neg_mul,neg_mul,neg_div]
  linarith only [h,hk]

theorem logDensity_reflect (v a p q y : ℝ) :
    GB2LogLaw.logDensity v a p q y=GB2LogLaw.logDensity (-v) a q p (-y) :=
  (UnivariateML.GBTGB2.logDensity_reflect v a p q y).symm

theorem left_slope {p : Parameter} (hp : p∈domain) {K : ℝ}
    (ha : 2≤exp (p 0)) (hQ : 4*K≤p 0*p 2*exp (p 0)) (hP : 4*K≤p 0*p 1) :
    K≤deriv (fun y ↦ logDensity y p) (logMode p-1) := by
  rw [show logMode p-1=logMode p+(-1) by ring,logDensity_deriv_mode_shift hp,
    mul_neg_one,exp_neg]
  have h := right_slope_lower (mul_pos hp.1 hp.2.2.1) (mul_pos hp.1 hp.2.1) ha
  have hk := le_min hP hQ
  have he : -(p 0*p 1)*(p 0*p 2)*((exp (p 0))⁻¹-1)/
      (p 0*p 2+(p 0*p 1)*(exp (p 0))⁻¹)=
      (p 0*p 2)*(p 0*p 1)*(exp (p 0)-1)/(p 0*p 1+(p 0*p 2)*exp (p 0)) := by
    field_simp [exp_ne_zero]
    ring
  rw [he]
  linarith only [h,hk]

theorem right_log_upper {p : Parameter} (hp : p∈domain) {K y : ℝ}
    (hK : 0≤K) (hder : deriv (fun y ↦ logDensity y p) (logMode p+1)≤ -K)
    (hy : logMode p+2≤y) :
    logDensity y p≤logDensity (logMode p) p-K := by
  let f : ℝ→ℝ := fun y ↦ logDensity y p
  let m := logMode p
  have hconc : ConcaveOn ℝ univ f :=
    UnivariateML.GBTGB2.logDensity_concave _ hp.1 hp.2.1 hp.2.2.1
  have hdif : DifferentiableAt ℝ f (m+1) :=
    (UnivariateML.GBTGB2.logDensity_deriv _ _ _ _ _).differentiableAt
  have hmode : f (m+1)≤f m := UnivariateML.GBTGB2.mode_max _ hp.1 hp.2.1 hp.2.2.1 _
  have hmy : m+1<y := by change logMode p+1<y; linarith
  have h := hconc.slope_le_deriv (mem_univ _) (mem_univ _) hmy hdif
  rw [slope_def_field] at h
  have hh := (div_le_iff₀ (sub_pos.mpr hmy)).mp (h.trans hder)
  have hdist : 1≤y-(m+1) := by change 1≤y-(logMode p+1); linarith
  nlinarith only [hh,hmode,mul_le_mul_of_nonneg_left hdist hK]

theorem left_log_upper {p : Parameter} (hp : p∈domain) {K y : ℝ}
    (hK : 0≤K) (hder : K≤deriv (fun y ↦ logDensity y p) (logMode p-1))
    (hy : y≤logMode p-2) :
    logDensity y p≤logDensity (logMode p) p-K := by
  let f : ℝ→ℝ := fun y ↦ logDensity y p
  let m := logMode p
  have hconc : ConcaveOn ℝ univ f :=
    UnivariateML.GBTGB2.logDensity_concave _ hp.1 hp.2.1 hp.2.2.1
  have hdif : DifferentiableAt ℝ f (m-1) :=
    (UnivariateML.GBTGB2.logDensity_deriv _ _ _ _ _).differentiableAt
  have hmode : f (m-1)≤f m := UnivariateML.GBTGB2.mode_max _ hp.1 hp.2.1 hp.2.2.1 _
  have hmy : y<m-1 := by change y<logMode p-1; linarith
  have h := hconc.deriv_le_slope (mem_univ _) (mem_univ _) hmy hdif
  rw [slope_def_field] at h
  have hh := (le_div_iff₀ (sub_pos.mpr hmy)).mp (hder.trans h)
  have hdist : 1≤m-1-y := by change 1≤logMode p-1-y; linarith
  nlinarith only [hh,hmode,mul_le_mul_of_nonneg_left hdist hK]


/-- On a positive-height superlevel, tail rates are bounded above whenever
the power is large. This excludes even paths with only one divergent rate. -/
theorem large_power_rates_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) (c : ℝ) :
    ∃ A M : ℝ, 0<A ∧ 0<M ∧ ∃ G : ℕ→Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w∈G n → 0<n ∧ ∀ q∈domain,
        c≤empiricalMean s (fun y ↦ logDensity y q) n w →
        A≤q 0 → q 0*q 1<M ∧ q 0*q 2<M := by
  let := law_isProbabilityMeasure hp
  obtain ⟨B,M₀,G₀,hG₀,hB⟩ := empirical_mode_bound hp s c
  let M₁ := max M₀ 0
  let B₁ := max B 1
  have hB₁ : 0<B₁ := zero_lt_one.trans_le (le_max_right _ _)
  have hPos (a b : ℝ) (hab : a<b) : 0<law p (Ioo a b) := interval_positive hp hab
  obtain ⟨η₁,hη₁,hG₁⟩ := BurrSeamConfine.window_event s hPos
    (show -M₁-4< -M₁-3 by linarith)
  obtain ⟨η₂,hη₂,hG₂⟩ := BurrSeamConfine.window_event s hPos
    (show M₁+3<M₁+4 by linarith)
  let η := min η₁ η₂
  have hη : 0<η := lt_min hη₁ hη₂
  let K := (|log B₁-c|+1)/η
  have hK : 0<K := div_pos (by positivity) hη
  let M := 4*K
  let A := max 1 (max (log 2) (log (M/exp c)))
  have hM : 0<M := by dsimp [M]; positivity
  have hA : 0<A := zero_lt_one.trans_le (le_max_left _ _)
  let G (n : ℕ) := G₀ n ∩
    (BurrSeamConfine.windowEvent s (-M₁-4) (-M₁-3) η₁ n ∩
      BurrSeamConfine.windowEvent s (M₁+3) (M₁+4) η₂ n)
  refine ⟨A,M,hA,hM,G,BurrSeamConfine.intersect_event hG₀
    (BurrSeamConfine.intersect_event hG₁ hG₂),?_⟩
  intro n w hw
  have hn := (hB n w hw.1).1
  refine ⟨hn,fun q hq hc hqa ↦ ?_⟩
  obtain ⟨hpk,hpkB,hm⟩ := (hB n w hw.1).2 q hq hc
  have hmode (y : ℝ) : logDensity y q≤logDensity (logMode q) q :=
    UnivariateML.GBTGB2.mode_max _ hq.1 hq.2.1 hq.2.2.1 _
  have hm' : |logMode q|≤M₁ := hm.trans (le_max_left _ _)
  have hpeak : logDensity (logMode q) q≤log B₁ := by
    rw [← log_exp (logDensity (logMode q) q)]
    exact log_le_log (exp_pos _) (hpkB.trans (le_max_left _ _))
  have hP : exp c≤q 0*q 1 := by
    have h := exp_le_exp.mpr (logDensity_le_tail_rates hq (logMode q)).1
    rw [exp_log (mul_pos hq.1 hq.2.1)] at h
    exact hpk.trans h
  have hQ : exp c≤q 0*q 2 := by
    have h := exp_le_exp.mpr (logDensity_le_tail_rates hq (logMode q)).2
    rw [exp_log (mul_pos hq.1 hq.2.2.1)] at h
    exact hpk.trans h
  have hE : 2≤exp (q 0) := by
    rw [← exp_log (by norm_num : (0:ℝ)<2)]
    exact exp_le_exp.mpr ((le_max_left _ _).trans ((le_max_right _ _).trans hqa))
  have hEM : M/exp c≤exp (q 0) := by
    rw [← exp_log (div_pos hM (exp_pos c))]
    exact exp_le_exp.mpr ((le_max_right _ _).trans ((le_max_right _ _).trans hqa))
  have hPE : M≤q 0*q 1*exp (q 0) := by
    calc
      _ = exp c*(M/exp c) := by field_simp
      _ ≤ _ := mul_le_mul hP hEM (div_pos hM (exp_pos c)).le (mul_pos hq.1 hq.2.1).le
  have hQE : M≤q 0*q 2*exp (q 0) := by
    calc
      _ = exp c*(M/exp c) := by field_simp
      _ ≤ _ := mul_le_mul hQ hEM (div_pos hM (exp_pos c)).le (mul_pos hq.1 hq.2.2.1).le
  have hgap : log B₁-K*η<c := by
    have he : K*η=|log B₁-c|+1 := by unfold K; field_simp
    rw [he]
    linarith [le_abs_self (log B₁-c)]
  constructor
  · by_contra! hrate
    have hder := left_slope hq hE hQE hrate
    have henvelope (y : ℝ) : logDensity y q≤
        log B₁-K*BurrSeamConfine.window (-M₁-4) (-M₁-3) y := by
      by_cases hy : y∈Ioo (-M₁-4) (-M₁-3)
      · rw [BurrSeamConfine.window,indicator_of_mem hy,mul_one]
        have hy' : y≤logMode q-2 := by
          linarith [hy.2,(abs_le.mp hm').1]
        exact (left_log_upper hq hK.le hder hy').trans (sub_le_sub_right hpeak K)
      · rw [BurrSeamConfine.window,indicator_of_notMem hy,mul_zero,sub_zero]
        exact (hmode _).trans hpeak
    have he := BurrSeamConfine.mean_le s (n:=n) (w:=w) henvelope
    rw [BurrSeamConfine.mean_affine s hn] at he
    have hwin : η≤empiricalMean s (BurrSeamConfine.window (-M₁-4) (-M₁-3)) n w :=
      (min_le_left _ _).trans hw.2.1.2
    linarith only [hc,he,hgap,mul_le_mul_of_nonneg_left hwin hK.le]
  · by_contra! hrate
    have hder := right_slope hq hE hPE hrate
    have henvelope (y : ℝ) : logDensity y q≤
        log B₁-K*BurrSeamConfine.window (M₁+3) (M₁+4) y := by
      by_cases hy : y∈Ioo (M₁+3) (M₁+4)
      · rw [BurrSeamConfine.window,indicator_of_mem hy,mul_one]
        have hy' : logMode q+2≤y := by
          linarith [hy.1,(abs_le.mp hm').2]
        exact (right_log_upper hq hK.le hder hy').trans (sub_le_sub_right hpeak K)
      · rw [BurrSeamConfine.window,indicator_of_notMem hy,mul_zero,sub_zero]
        exact (hmode _).trans hpeak
    have he := BurrSeamConfine.mean_le s (n:=n) (w:=w) henvelope
    rw [BurrSeamConfine.mean_affine s hn] at he
    have hwin : η≤empiricalMean s (BurrSeamConfine.window (M₁+3) (M₁+4)) n w :=
      (min_le_right _ _).trans hw.2.2.2
    linarith only [hc,he,hgap,mul_le_mul_of_nonneg_left hwin hK.le]

theorem excludes_mixed_large_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) :
    ∃ A>0,∃ M>0,∃ δ>0,Excludes P (meanGap s logDensity p)
      {q∈domain | A≤q 0 ∧ (M≤q 0*q 1 ∨ M≤q 0*q 2)} δ := by
  let := law_isProbabilityMeasure hp
  let c := (∫ y,logDensity y p ∂law p)-1
  obtain ⟨A,M,hA,hM,G,hG,hbound⟩ := large_power_rates_event hp s c
  refine ⟨A,hA,M,hM,?_⟩
  apply excludes_of_mean_bound s (t:=fun y ↦ logDensity y p) (g:=fun _ ↦ c)
    (GB2LogLaw.measurable_logDensity _ _ _ _) (integrable_logDensity hp hp)
    measurable_const (integrable_const _) (by simp [c]) G hG
  intro n w hw q hq
  obtain ⟨hn,h⟩ := hbound n w hw
  have hb : empiricalMean s (fun y ↦ logDensity y q) n w<c := by
    by_contra! hc
    obtain ⟨h1,h2⟩ := h q hq.1 hc hq.2.1
    rcases hq.2.2 with he|he
    · exact h1.not_ge he
    · exact h2.not_ge he
  have hc : empiricalMean s (fun _ ↦ c) n w=c := by
    simpa using BurrSeamConfine.mean_affine s (w:=w) hn c 0 (fun _ ↦ 0)
  rw [hc]
  unfold meanGap
  linarith


/-- All large-power paths are uniformly excluded at an interior GB2 truth,
including mixed and cutoff paths as well as bounded-rate double Pareto. -/
theorem excludes_large_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p∈domain)
    (s : IIDSample P (law p)) :
    ∃ A>0,∃ δ>0,Excludes P (meanGap s logDensity p)
      {q∈domain | A≤q 0} δ := by
  obtain ⟨A₁,hA₁,M,hM,δ₁,hδ₁,h₁⟩ := excludes_mixed_large_power hp s
  obtain ⟨A₂,hA₂,δ₂,hδ₂,h₂⟩ :=
    GB2DoubleParetoEnvelope.excludes_large_power_bounded_tail_rates hp s hM
  refine ⟨max A₁ A₂,hA₁.trans_le (le_max_left _ _),min δ₁ δ₂,lt_min hδ₁ hδ₂,
    (h₁.union h₂).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : M≤q 0*q 1 ∨ M≤q 0*q 2
  · exact Or.inl ⟨hq.1,(le_max_left _ _).trans hq.2,h⟩
  · push_neg at h
    exact Or.inr ⟨hq.1,(le_max_right _ _).trans hq.2,h.1.le,h.2.le⟩

end
end Asymptotics.GB2
end
