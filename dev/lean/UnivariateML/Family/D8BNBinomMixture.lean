module

public import UnivariateML.Family.D7BNBinom
public import Mathlib.Probability.Distributions.Beta
public import Mathlib.Probability.Distributions.Gamma
import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap
import Mathlib.MeasureTheory.Integral.Prod
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Probability.Distributions.Poisson.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
## Deviations

The gamma mixing step is verified directly from the integral. Exact
algebraic comparisons at nonrational critical rates remain separate.
-/

@[expose] public section

open Real Set Filter MeasureTheory ProbabilityTheory
open scoped Topology BigOperators

namespace UnivariateML.D8BNBinomMixture

private noncomputable def pois (k : ℕ) (t : ℝ) : ℝ :=
  exp (-t)*t^k/k.factorial

private theorem ae_gamma_pos {r : ℝ} (hr : 0 < r) :
    ∀ᵐ t ∂gammaMeasure r 1, 0 < t := by
  rw [gammaMeasure,ae_withDensity_iff (by unfold gammaPDF; fun_prop)]
  filter_upwards [show ∀ᵐ x : ℝ ∂volume, x ≠ 0 by simp [ae_iff, measure_singleton]] with t ht
  intro he
  by_contra! h
  exact he (gammaPDF_of_neg (lt_of_le_of_ne h (show t ≠ 0 from ht)))

private theorem ae_beta_interior (a b : ℝ) :
    ∀ᵐ p ∂betaMeasure a b, p ∈ Ioo 0 1 := by
  rw [betaMeasure,ae_withDensity_iff (by unfold betaPDF; fun_prop)]
  filter_upwards with p
  intro hp
  by_contra! hn
  by_cases h0 : p ≤ 0
  · exact hp (betaPDF_eq_zero_of_nonpos h0)
  · exact hp (betaPDF_eq_zero_of_one_le (le_of_not_gt (fun h ↦ hn ⟨lt_of_not_ge h0,h⟩)))

private theorem gamma_conditional_poisson (k : ℕ) {r p : ℝ} (hr : 0 < r)
    (hp : p ∈ Ioo (0 : ℝ) 1) :
    (∫ t, pois k (((1-p)/p)*t) ∂gammaMeasure r 1) =
      Gamma (r+(k : ℝ))/Gamma r / k.factorial * p^r*(1-p)^k := by
  have hq := sub_pos.mpr hp.2
  let c := (1-p)/p
  have hc : 0 < c := div_pos hq hp.1
  let C := c^k/(Gamma r*k.factorial)
  unfold gammaMeasure
  rw [integral_withDensity_eq_integral_toReal_smul
    (f := gammaPDF r 1) (by unfold gammaPDF; fun_prop)
    (Eventually.of_forall fun _ ↦ ENNReal.ofReal_lt_top)]
  have H : (fun t ↦ (gammaPDF r 1 t).toReal • pois k (c*t)) =ᵐ[volume]
      (Ioi (0 : ℝ)).indicator (fun t ↦ C*(t^(r+k-1)*exp (-((1+c)*t)))) := by
    filter_upwards [show ∀ᵐ x : ℝ ∂volume, x ≠ 0 by simp [ae_iff, measure_singleton]] with t ht
    by_cases ht' : t ∈ Ioi (0 : ℝ)
    · have ht'' : 0 < t := ht'
      rw [indicator_of_mem ht',gammaPDF_of_nonneg ht''.le,ENNReal.toReal_ofReal (by positivity)]
      have hpw : t^(r-1)*t^k = t^(r+k-1) := by
        rw [← rpow_natCast,← rpow_add ht'']
        congr 1
        ring
      have hep : exp (-t)*exp (-(c*t)) = exp (-((1+c)*t)) := by
        rw [← exp_add]
        congr 1
        ring
      unfold pois C
      simp only [one_rpow,one_mul,one_div,smul_eq_mul,mul_pow]
      calc
        _ = c^k/(Gamma r*k.factorial) * ((t^(r-1)*t^k)*(exp (-t)*exp (-(c*t)))) := by
          have hk : (k.factorial : ℝ) ≠ 0 := by positivity
          field_simp [(Gamma_pos_of_pos hr).ne',hk]
        _ = _ := by rw [hpw,hep]
    · rw [indicator_of_notMem ht', gammaPDF_of_neg
        (lt_of_le_of_ne (le_of_not_gt (show ¬ 0 < t from ht')) ht),
        ENNReal.toReal_zero,zero_smul]
  rw [integral_congr_ae H,integral_indicator measurableSet_Ioi,integral_const_mul,
    integral_rpow_mul_exp_neg_mul_Ioi (show 0 < r+(k : ℝ) by positivity) (by positivity)]
  have he : 1/(1+c) = p := by
    dsimp [c]
    have h : 1 + (1-p)/p = 1/p := by field_simp [hp.1.ne']; ring
    rw [h,div_div_cancel₀ (show (1 : ℝ) ≠ 0 by norm_num)]
  rw [he,rpow_add hp.1,rpow_natCast]
  dsimp [C,c]
  rw [div_pow]
  have hpw := (pow_pos hp.1 k).ne'
  have hk : (k.factorial : ℝ) ≠ 0 := by positivity
  field_simp [(Gamma_pos_of_pos hr).ne',hpw,hk]

private theorem beta_integral_power {a b r : ℝ}
    (ha : 0 < a) (hb : 0 < b) (hr : 0 < r) (k : ℕ) :
    (∫ p, p^r*(1-p)^k ∂betaMeasure a b) = beta (a+r) (b+k)/beta a b := by
  have hp (p : ℝ) : (betaPDF a b p).toReal * (p^r*(1-p)^k) =
      (beta (a+r) (b+k)/beta a b)*(betaPDF (a+r) (b+k) p).toReal := by
    by_cases hP : p ∈ Ioo (0 : ℝ) 1
    · have hp0 : 0 < p := hP.1
      have hp1 : p < 1 := hP.2
      have hq := sub_pos.mpr hp1
      have hb' : 0 < b+(k : ℝ) := by positivity
      rw [betaPDF_of_pos_lt_one hp0 hp1,betaPDF_of_pos_lt_one hp0 hp1,
        ENNReal.toReal_ofReal (mul_nonneg (mul_nonneg
          (one_div_nonneg.mpr (beta_pos ha hb).le) (rpow_nonneg hp0.le _))
          (rpow_nonneg hq.le _)),
        ENNReal.toReal_ofReal (mul_nonneg (mul_nonneg
          (one_div_nonneg.mpr (beta_pos (add_pos ha hr) hb').le) (rpow_nonneg hp0.le _))
          (rpow_nonneg hq.le _))]
      have p1 : p^(a-1)*p^r = p^(a+r-1) := by
        rw [← rpow_add hp0]
        congr 1
        ring
      have p2 : (1-p)^(b-1)*(1-p)^k = (1-p)^(b+k-1) := by
        rw [← rpow_natCast,← rpow_add hq]
        congr 1
        ring
      calc
        _ = ((p^(a-1)*p^r)*((1-p)^(b-1)*(1-p)^k))/(beta a b) := by ring
        _ = _ := by
          rw [p1,p2]
          field_simp [(beta_pos ha hb).ne',(beta_pos (add_pos ha hr) hb').ne']
    · by_cases h0 : p ≤ 0
      · simp [betaPDF_eq_zero_of_nonpos h0]
      · have h1 : 1 ≤ p := le_of_not_gt (fun h ↦ hP ⟨lt_of_not_ge h0,h⟩)
        simp [betaPDF_eq_zero_of_one_le h1]
  unfold betaMeasure
  rw [integral_withDensity_eq_integral_toReal_smul
    (f := betaPDF a b) (by unfold betaPDF; fun_prop)
    (Eventually.of_forall fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [smul_eq_mul,hp]
  rw [integral_const_mul,integral_eq_lintegral_of_nonneg_ae]
  · have hEq (u : ℝ) : ENNReal.ofReal (betaPDF (a+r) (b+k) u).toReal =
        betaPDF (a+r) (b+k) u := ENNReal.ofReal_toReal ENNReal.ofReal_ne_top
    simp only [hEq,lintegral_betaPDF_eq_one (add_pos ha hr) (show 0 < b+(k : ℝ) by positivity),
      ENNReal.toReal_one,mul_one]
  · exact Eventually.of_forall fun _ ↦ ENNReal.toReal_nonneg
  · exact (show Measurable (fun x ↦ (betaPDF (a+r) (b+k) x).toReal) by
      unfold betaPDF; fun_prop).aestronglyMeasurable

private theorem gamma_rise (k : ℕ) {z : ℝ} (hz : 0 < z) :
    Gamma (z+k) = Gamma z * ∏ j ∈ Finset.range k, (z+j) := by
  induction k with
  | zero => simp
  | succ k ih =>
    rw [Nat.cast_succ,← add_assoc,Gamma_add_one (by positivity),ih,Finset.prod_range_succ]
    ring

private theorem mass_as_beta {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b)
    (k : ℕ) :
    Gamma (r+k)/Gamma r/k.factorial * (beta (a+r) (b+k)/beta a b) =
      Base8bBNBinom.gammaMass k r a b := by
  have hA : 0 < a+r+b := by positivity
  have hR := Finset.prod_pos (s := Finset.range k)
    (f := fun j : ℕ ↦ a+r+b+(j : ℝ)) (fun _ _ ↦ by positivity)
  unfold beta Base8bBNBinom.gammaMass
  rw [show a+r+(b+(k : ℝ)) = a+r+b+k by ring, gamma_rise k hr,
    gamma_rise k hb,gamma_rise k hA]
  have hF : (∏ j ∈ Finset.range k, ((j : ℝ)+1)) = (k.factorial : ℝ) := by
    exact_mod_cast (Nat.factorial_eq_prod_range_add_one k).symm
  simp only [Finset.prod_div_distrib,Finset.prod_mul_distrib,hF]
  field_simp [(Gamma_pos_of_pos hr).ne',(Gamma_pos_of_pos ha).ne',
    (Gamma_pos_of_pos hb).ne',(Gamma_pos_of_pos (add_pos ha hb)).ne',
    (Gamma_pos_of_pos hA).ne',hR.ne'] <;> ring

private noncomputable def rate (q : ℝ × ℝ) : ℝ := ((1-q.1)/q.1)*q.2

private theorem rate_measurable : Measurable rate := by unfold rate; fun_prop

private theorem pois_measurable (k : ℕ) : Measurable (pois k) := by unfold pois; fun_prop

private theorem pois_le_one (k : ℕ) {t : ℝ} (ht : 0 ≤ t) : pois k t ≤ 1 := by
  have H : HasSum (fun j ↦ pois j t) 1 := hasSum_one_poissonMeasure ⟨t,ht⟩
  simpa using sum_le_hasSum {k} (fun j _ ↦ show 0 ≤ pois j t by unfold pois; positivity) H

private theorem pair_ae {r a b : ℝ} (hr : 0 < r) :
    ∀ᵐ z ∂(betaMeasure a b).prod (gammaMeasure r 1), z.1 ∈ Ioo 0 1 ∧ 0 < z.2 := by
  letI := isProbabilityMeasure_gammaMeasure hr (zero_lt_one : (0 : ℝ) < 1)
  rw [Measure.ae_prod_iff_ae_ae (by
    change MeasurableSet ((Prod.fst ⁻¹' Ioo (0 : ℝ) 1) ∩ (Prod.snd ⁻¹' Ioi (0 : ℝ)))
    exact (measurableSet_Ioo.preimage measurable_fst).inter
      (measurableSet_Ioi.preimage measurable_snd))]
  filter_upwards [ae_beta_interior a b] with u hu
  exact (ae_gamma_pos hr).mono fun v hv ↦ ⟨hu,hv⟩

private theorem mixture_eq {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (k : ℕ) :
    (∫ z, pois k (rate z) ∂(betaMeasure a b).prod (gammaMeasure r 1)) =
      Base8bBNBinom.gammaMass k r a b := by
  letI := isProbabilityMeasureBeta ha hb
  letI := isProbabilityMeasure_gammaMeasure hr (zero_lt_one : (0 : ℝ) < 1)
  have hI : Integrable (fun z ↦ pois k (rate z)) ((betaMeasure a b).prod (gammaMeasure r 1)) := by
    apply (integrable_const (1 : ℝ)).mono' ((pois_measurable k).comp rate_measurable).aestronglyMeasurable
    filter_upwards [pair_ae (a := a) (b := b) hr] with z hz
    have hR : 0 < rate z := mul_pos (div_pos (sub_pos.mpr hz.1.2) hz.1.1) hz.2
    change ‖pois k (rate z)‖ ≤ 1
    rw [Real.norm_eq_abs,abs_of_nonneg (show 0 ≤ pois k (rate z) by unfold pois; positivity)]
    exact pois_le_one k hR.le
  rw [integral_prod _ hI,← mass_as_beta hr ha hb k]
  have hEq : (fun p ↦ ∫ t, pois k (rate (p,t)) ∂gammaMeasure r 1) =ᵐ[betaMeasure a b]
      (fun p ↦ (Gamma (r+k)/Gamma r/k.factorial) * (p^r*(1-p)^k)) := by
    filter_upwards [ae_beta_interior a b] with p hp
    simpa only [rate,mul_assoc] using gamma_conditional_poisson k hr hp
  rw [integral_congr_ae hEq,integral_const_mul,beta_integral_power ha hb hr]

/-- Every beta-negative-binomial count mass is the Poisson kernel averaged
over an independent beta probability and gamma variable. -/
theorem poisson_mixture_mass {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) (k : ℕ) :
    (∫ z : ℝ × ℝ, exp (-(((1-z.1)/z.1)*z.2))*(((1-z.1)/z.1)*z.2)^k/k.factorial
      ∂(betaMeasure a b).prod (gammaMeasure r 1)) =
      Base8bBNBinom.gammaMass k r a b :=
  mixture_eq hr ha hb k

private theorem pos_beta_interval {a b l u : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hl : 0 ≤ l) (hu : u ≤ 1) (h : l < u) :
    0 < betaMeasure a b (Ioo l u) := by
  rw [betaMeasure,withDensity_apply _ measurableSet_Ioo,
    setLIntegral_pos_iff (by unfold betaPDF; fun_prop)]
  apply lt_of_lt_of_le (isOpen_Ioo.measure_pos volume (nonempty_Ioo.mpr h))
  apply measure_mono
  intro t ht
  exact ⟨(ENNReal.ofReal_pos.mpr (betaPDFReal_pos (hl.trans_lt ht.1)
    (ht.2.trans_le hu) ha hb)).ne',ht⟩

private theorem pos_gamma_interval {r l u : ℝ} (hr : 0 < r) (hl : 0 ≤ l) (h : l < u) :
    0 < gammaMeasure r 1 (Ioo l u) := by
  rw [gammaMeasure,withDensity_apply _ measurableSet_Ioo,
    setLIntegral_pos_iff (by unfold gammaPDF; fun_prop)]
  apply lt_of_lt_of_le (isOpen_Ioo.measure_pos volume (nonempty_Ioo.mpr h))
  apply measure_mono
  intro t ht
  exact ⟨(ENNReal.ofReal_pos.mpr (gammaPDFReal_pos hr one_pos (hl.trans_lt ht.1))).ne',ht⟩

/-- The supporting inequality rules out every finite triple. Its Poisson
height is the likelihood supremum, with strict loss at every finite point. -/
theorem poisson_support_excludes {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) {μ : ℝ}
    (hμ : 0 < μ)
    (hs : ∀ t ≥ 0, (∑ i, exp (μ-t)*(t/μ)^(x i))/n ≤ 1) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0 ×ˢ Ioi 0
    let L := fun z : ℝ × ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) z.1 z.2.1 z.2.2
    let Q := ∏ i, exp (-μ)*μ^(x i)/(x i).factorial
    IsLUB (L '' D) Q ∧ ∀ z ∈ D, L z < Q := by
  intro D L Q
  have loss (r a b : ℝ) (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
      L (r,a,b) < Q := by
    let M := (betaMeasure a b).prod (gammaMeasure r 1)
    let ν := M.map rate
    letI := isProbabilityMeasureBeta ha hb
    letI := isProbabilityMeasure_gammaMeasure hr (zero_lt_one : (0 : ℝ) < 1)
    letI : IsProbabilityMeasure M := inferInstanceAs (IsProbabilityMeasure
      ((betaMeasure a b).prod (gammaMeasure r 1)))
    letI : IsProbabilityMeasure ν := (Measure.isProbabilityMeasure_map_iff rate_measurable.aemeasurable).mpr inferInstance
    let K (i : Fin n) (t : ℝ) := exp (μ-t)*(t/μ)^(x i)
    let S (t : ℝ) := (∑ i, K i t)/n
    have hKM (i : Fin n) : Measurable (K i) := by unfold K; fun_prop
    have hSM : Measurable S := by
      unfold S
      exact (Finset.measurable_fun_sum _ (fun i _ ↦ hKM i)).div_const _
    have hν : ∀ᵐ t ∂ν, 0 ≤ t := by
      rw [ae_map_iff rate_measurable.aemeasurable measurableSet_Ici]
      exact (pair_ae (a := a) (b := b) hr).mono fun z hz ↦
        (mul_pos (div_pos (sub_pos.mpr hz.1.2) hz.1.1) hz.2).le
    have integrableK (i : Fin n) : Integrable (K i) ν := by
      apply (integrable_const (n : ℝ)).mono' (hKM i).aestronglyMeasurable
      filter_upwards [hν] with t ht
      have nonneg (j : Fin n) : 0 ≤ K j t := by unfold K; positivity
      rw [Real.norm_eq_abs,abs_of_nonneg (nonneg i)]
      have H : (∑ i, K i t)/n ≤ 1 := hs t ht
      exact (Finset.single_le_sum (fun j _ ↦ nonneg j) (Finset.mem_univ i)).trans
        (by simpa using (div_le_iff₀ (Nat.cast_pos.mpr hn)).mp H)
    have hKE (i : Fin n) (t : ℝ) : K i t = pois (x i) t / pois (x i) μ := by
      unfold K pois
      rw [div_pow,show μ-t = -t-(-μ) by ring,exp_sub]
      field_simp [(exp_pos (-μ)).ne',(pow_pos hμ (x i)).ne',
        show ((x i).factorial : ℝ) ≠ 0 by positivity]
    have hI (i : Fin n) : (∫ t, K i t ∂ν) =
        Base8bBNBinom.gammaMass (x i) r a b / pois (x i) μ := by
      rw [integral_map rate_measurable.aemeasurable (hKM i).aestronglyMeasurable]
      change (∫ z, K i (rate z) ∂M) = _
      simp_rw [hKE]
      rw [integral_div]
      unfold M
      rw [mixture_eq hr ha hb]
    have hS0 : Tendsto S atTop (𝓝 0) := by
      have hK0 (i : Fin n) : Tendsto (K i) atTop (𝓝 0) := by
        unfold K
        have H := (tendsto_pow_mul_exp_neg_atTop_nhds_zero (x i)).const_mul (exp μ/μ^(x i))
        rw [mul_zero] at H
        apply H.congr
        intro t
        rw [div_pow,sub_eq_add_neg,exp_add]
        ring
      simpa only [Finset.sum_const_zero,zero_div] using
        (tendsto_finsetSum Finset.univ (fun i _ ↦ hK0 i)).div_const (n : ℝ)
    obtain ⟨T,hT⟩ := eventually_atTop.mp (hS0.eventually (gt_mem_nhds (zero_lt_one : (0 : ℝ) < 1)))
    let R := max T 1
    have hR : 0 < R := one_pos.trans_le (le_max_right _ _)
    have hstrict : 0 < ν {t | S t < 1} := by
      unfold ν
      rw [Measure.map_apply rate_measurable (measurableSet_lt hSM measurable_const)]
      have hrect : Ioo (1/4 : ℝ) (1/2) ×ˢ Ioo R (R+1) ⊆ rate ⁻¹' {t | S t < 1} := by
        intro z hz
        have hq : 1 ≤ (1-z.1)/z.1 := by
          apply (le_div_iff₀ (by linarith [hz.1.1])).mpr
          linarith [hz.1.2]
        have hz2 : 0 < z.2 := hR.trans hz.2.1
        have he : z.2 ≤ rate z := by unfold rate; nlinarith only [mul_nonneg (sub_nonneg.mpr hq) hz2.le]
        exact hT (rate z) ((le_max_left _ _).trans (hz.2.1.le.trans he))
      apply lt_of_lt_of_le _ (measure_mono hrect)
      unfold M
      rw [Measure.prod_prod]
      exact ENNReal.mul_pos_iff.mpr
        ⟨pos_beta_interval ha hb (by norm_num) (by norm_num) (by norm_num),
          pos_gamma_interval hr hR.le (lt_add_of_pos_right _ one_pos)⟩
    have mass (i : Fin n) : 0 < Base8bBNBinom.gammaMass (x i) r a b := by
      unfold Base8bBNBinom.gammaMass
      exact mul_pos (by positivity) (Finset.prod_pos fun _ _ ↦ by positivity)
    have poisP (i : Fin n) : 0 < pois (x i) μ := by unfold pois; positivity
    have hsum := D7BNBinom.poisson_mixture_support hn x μ ν integrableK
      (fun i ↦ by rw [hI]; exact div_pos (mass i) (poisP i)) (hν.mono fun t ht ↦ hs t ht) hstrict
    have hLog (i : Fin n) :
        log (∫ t, K i t ∂ν) = log (Base8bBNBinom.gammaMass (x i) r a b) - log (pois (x i) μ) := by
      rw [hI,log_div (mass i).ne' (poisP i).ne']
    change (∑ i, log (∫ t, K i t ∂ν)) < 0 at hsum
    simp_rw [hLog,Finset.sum_sub_distrib] at hsum
    apply (log_lt_log_iff (Finset.prod_pos fun i _ ↦ mass i)
      (Finset.prod_pos fun i _ ↦ poisP i)).mp
    rw [log_prod (fun i _ ↦ (mass i).ne'),log_prod (fun i _ ↦ (poisP i).ne')]
    exact sub_neg.mp hsum
  have strict : ∀ z ∈ D, L z < Q := fun z hz ↦ loss z.1 z.2.1 z.2.2 hz.1 hz.2.1 hz.2.2
  refine ⟨⟨?_,?_⟩,strict⟩
  · rintro _ ⟨z,hz,rfl⟩
    exact (strict z hz).le
  · intro B hB
    exact (D7BNBinom.all_free_face_lower_bounds x (fun r hr a ha b hb ↦
      hB ⟨(r,a,b),⟨hr,ha,hb⟩,rfl⟩)).2 μ hμ

private theorem adjacent_histogram_support {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (j : ℕ) (hx : ∀ i, x i = j ∨ x i = j+1) (hm : 0 < NegBinomial.mean x) :
    ∀ t ≥ 0, (∑ i, exp (NegBinomial.mean x-t)*(t/NegBinomial.mean x)^(x i))/n ≤ 1 := by
  classical
  let w (i : Fin n) : ℝ := if x i = j+1 then 1 else 0
  let W := (∑ i, w i)/n
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hw (i : Fin n) : w i ∈ Icc 0 1 := by unfold w; split <;> simp
  have hW : W ∈ Icc 0 1 := by
    refine ⟨div_nonneg (Finset.sum_nonneg fun i _ ↦ (hw i).1) hn'.le,
      (div_le_one hn').mpr ?_⟩
    simpa using Finset.sum_le_sum (s := Finset.univ) (g := fun _ : Fin n ↦ (1 : ℝ)) (fun i _ ↦ (hw i).2)
  have hX (i : Fin n) : (x i : ℝ) = (j : ℝ)+w i := by
    rcases hx i with h | h
    · simp [w,h]
    · simp [w,h]
  have hμ : NegBinomial.mean x = (j : ℝ)+W := by
    unfold NegBinomial.mean NegBinomial.total W
    simp_rw [hX,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    rw [add_div,mul_comm (n : ℝ) (j : ℝ),mul_div_cancel_right₀ _ hn'.ne']
  rw [hμ] at hm ⊢
  intro t ht
  let u := t/((j : ℝ)+W)
  let A := exp ((j : ℝ)+W-t)*u^j
  have h (i : Fin n) :
      exp ((j : ℝ)+W-t)*u^(x i) = A*(1-w i+w i*u) := by
    rcases hx i with hh | hh
    · simp [w,hh,A]
    · simp [w,hh,A,pow_succ,mul_assoc]
  change (∑ i, exp ((j : ℝ)+W-t)*u^(x i))/n ≤ 1
  simp_rw [h,← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_mul]
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one]
  have he : A*((n : ℝ)-∑ i, w i+(∑ i, w i)*u)/n = A*(1-W+W*u) := by
    dsimp [W]
    field_simp [hn'.ne']
  rw [he]
  exact (D7BNBinom.adjacent_poisson_support j hW hm).1 t ht

/-- The supporting inequality excludes finite fits, including adjacent
histograms of positive mean. The canonical chart restores both labels
exactly when size differs from beta. -/
theorem all_free_poisson_support_and_orbits {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let μ := NegBinomial.mean x
    let D : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0 ×ˢ Ioi 0
    let C : Set (ℝ × ℝ × ℝ) := {q ∈ D | q.1 ≤ q.2.2}
    let L := fun q : ℝ × ℝ × ℝ ↦ ∏ i, Base8bBNBinom.gammaMass (x i) q.1 q.2.1 q.2.2
    let Q := ∏ i, exp (-μ)*μ^(x i)/(x i).factorial
    let swap := fun q : ℝ × ℝ × ℝ ↦ (q.2.2,q.2.1,q.1)
    (0 < μ → ((∀ t ≥ 0, (∑ i, exp (μ-t)*(t/μ)^(x i))/n ≤ 1) ∨
        (∃ j : ℕ, ∀ i, x i = j ∨ x i = j+1)) →
      IsLUB (L '' D) Q ∧ ∀ z ∈ D, L z < Q) ∧
    (∀ q ∈ D, IsMaxOn L D q ↔
      ∃ c ∈ C, IsMaxOn L C c ∧ (q = c ∨ q = swap c)) ∧
    (∀ c ∈ C, swap c = c ↔ c.1 = c.2.2) := by
  intro μ D C L Q swap
  constructor
  · intro hm h
    apply poisson_support_excludes hn x hm
    exact h.elim id (fun ⟨j,hj⟩ ↦ adjacent_histogram_support hn x j hj hm)
  have hswap {q : ℝ × ℝ × ℝ} (hq : q ∈ D) : swap q ∈ D := ⟨hq.2.2,hq.2.1,hq.1⟩
  have hL (q : ℝ × ℝ × ℝ) : L (swap q) = L q := by
    apply Finset.prod_congr rfl
    intro i _
    simp only [swap,Base8bBNBinom.gammaMass,add_right_comm q.2.1 q.1 q.2.2,
      mul_comm (Gamma (q.2.1+q.1)), mul_comm (a := q.2.2+_)]
  have hss (q : ℝ × ℝ × ℝ) : swap (swap q) = q := by cases q; rfl
  have hf {q : ℝ × ℝ × ℝ} (hq : q ∈ D) :
      ∃ c ∈ C, (q = c ∨ q = swap c) ∧ L c = L q := by
    rcases le_total q.1 q.2.2 with h | h
    · exact ⟨q,⟨hq,h⟩,Or.inl rfl,rfl⟩
    · exact ⟨swap q,⟨hswap hq,h⟩,Or.inr (hss q).symm,hL q⟩
  refine ⟨fun q hq ↦ ⟨?_, ?_⟩, ?_⟩
  · intro h
    obtain ⟨c,hc,he,hl⟩ := hf hq
    exact ⟨c,hc,fun r hr ↦ (h hr.1).trans_eq hl.symm,he⟩
  · rintro ⟨c,_,hm,he⟩ r hr
    have hqc : L q = L c := he.elim (congrArg L) (fun h ↦ (congrArg L h).trans (hL c))
    obtain ⟨t,ht,_,hl⟩ := hf hr
    exact hl.symm.trans_le ((hm ht).trans_eq hqc.symm)
  · rintro ⟨r,a,b⟩ _
    exact ⟨fun h ↦ (congrArg Prod.fst h).symm,fun h ↦ by change r = b at h; subst r; rfl⟩

/-- The full beta-negative-binomial count mass sums to one. -/
theorem count_mass_normalized {r a b : ℝ} (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) :
    HasSum (fun k ↦ Base8bBNBinom.gammaMass k r a b) 1 := by
  let M := (betaMeasure a b).prod (gammaMeasure r 1)
  letI := isProbabilityMeasureBeta ha hb
  letI := isProbabilityMeasure_gammaMeasure hr (zero_lt_one : (0 : ℝ) < 1)
  letI : IsProbabilityMeasure M := inferInstanceAs (IsProbabilityMeasure
    ((betaMeasure a b).prod (gammaMeasure r 1)))
  let F (n : ℕ) (z : ℝ × ℝ) := ∑ k ∈ Finset.range n, pois k (rate z)
  have hrate : ∀ᵐ z ∂M, 0 ≤ rate z :=
    (pair_ae (a := a) (b := b) hr).mono fun z hz ↦
      (mul_pos (div_pos (sub_pos.mpr hz.1.2) hz.1.1) hz.2).le
  have hmeas (k : ℕ) : Measurable (fun z ↦ pois k (rate z)) :=
    (pois_measurable k).comp rate_measurable
  have hI (k : ℕ) : Integrable (fun z ↦ pois k (rate z)) M := by
    apply (integrable_const (1 : ℝ)).mono' (hmeas k).aestronglyMeasurable
    filter_upwards [hrate] with z hz
    change ‖pois k (rate z)‖ ≤ _
    have H : 0 ≤ pois k (rate z) := by unfold pois; positivity
    rw [Real.norm_eq_abs,abs_of_nonneg H]
    exact pois_le_one k hz
  have hsum {z : ℝ × ℝ} (hz : 0 ≤ rate z) : HasSum (fun k ↦ pois k (rate z)) 1 :=
    hasSum_one_poissonMeasure ⟨rate z,hz⟩
  have hdom (n : ℕ) : ∀ᵐ z ∂M, ‖F n z‖ ≤ 1 := by
    filter_upwards [hrate] with z hz
    have hpos (k : ℕ) : 0 ≤ pois k (rate z) := by unfold pois; positivity
    rw [Real.norm_eq_abs,abs_of_nonneg (Finset.sum_nonneg fun k _ ↦ hpos k)]
    exact sum_le_hasSum _ (fun k _ ↦ hpos k) (hsum hz)
  have H := tendsto_integral_of_dominated_convergence (f := fun _ ↦ (1 : ℝ))
    (fun _ ↦ (1 : ℝ)) (fun n ↦
      (Finset.measurable_fun_sum (Finset.range n) (fun k _ ↦ hmeas k)).aestronglyMeasurable)
    (integrable_const 1) hdom (hrate.mono fun _ hz ↦ (hsum hz).tendsto_sum_nat)
  rw [hasSum_iff_tendsto_nat_of_nonneg]
  · simp only [integral_const,probReal_univ,smul_eq_mul,one_mul] at H
    apply H.congr
    intro n
    rw [integral_finsetSum _ (fun k _ ↦ hI k)]
    exact Finset.sum_congr rfl fun k _ ↦ mixture_eq hr ha hb k
  · intro k
    unfold Base8bBNBinom.gammaMass
    exact mul_nonneg (by positivity) (Finset.prod_nonneg fun _ _ ↦ by positivity)

end UnivariateML.D8BNBinomMixture
end
