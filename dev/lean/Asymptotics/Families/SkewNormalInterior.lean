module

public import Asymptotics.Confine.SkewNormal
public import Asymptotics.Families.StudentSmallDfConfine
import all Asymptotics.Singular.SkewNormalConsistency
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Direct-coordinate regular skew normal -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.SkewNormalInterior

open Singular.SkewNormal (directDomain density density_pos density_integral directDomain_open
  directLogDensity directLogDensity_formula directLogDensity_upper directLogDensity_measurable
  directLogDensity_continuousOn logConstant millsRatio millsRatio_hasDerivAt
  millsRatio_linear_bound logCDF_abs_bound)
open UnivariateML.SkewLSGaussian (φ Φ phi_formula phi_pos cdf_pos cdf_zero
  cdf_lt_one cdf_strictMono cdf_continuous cdf_hasDerivAt cdf_atBot cdf_atTop mills)

abbrev V := EuclideanSpace ℝ (Fin 3)

noncomputable def law (p : V) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_continuous (p : V) : Continuous (fun x ↦ density x p) := by
  unfold density
  have hz : Continuous (fun x : ℝ ↦ (x-p 0)/p 1) :=
    (continuous_id.sub continuous_const).div_const _
  exact ((continuous_const (y := 2/p 1)).mul (Singular.SkewNormal.phi_continuous.comp hz)).mul
    (cdf_continuous.comp ((continuous_const (y := p 2)).mul hz))

theorem density_measurable (p : V) : Measurable (fun x ↦ density x p) :=
  (density_continuous p).measurable

theorem density_integrable {p : V} (hp : p ∈ directDomain) :
    Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p ∈ directDomain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x hp).le),density_integral hp,ENNReal.ofReal_one]

theorem law_null_iff {p : V} (hp : p ∈ directDomain) (A : Set ℝ) :
    law p A = 0 ↔ volume A = 0 := by
  rw [law,withDensity_apply_eq_zero (density_measurable p).ennreal_ofReal]
  have he : {x : ℝ | ENNReal.ofReal (density x p) ≠ 0} = univ := by
    ext x
    simp [(density_pos x hp).le,(density_pos x hp).ne',density_pos x hp]
  rw [he,univ_inter]

theorem integral_law {p : V} (hp : p ∈ directDomain) (f : ℝ → ℝ) :
    (∫ x, f x ∂law p) = ∫ x, density x p * f x := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ hp).le,smul_eq_mul]

theorem integrable_law_iff {p : V} (hp : p ∈ directDomain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p * f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density x p)).toReal = density x p :=
    ENNReal.toReal_ofReal (density_pos x hp).le
  simp only [he,smul_eq_mul]

/-- Uniform Gaussian density envelope, with every finite power integrable. -/
theorem compact_density_envelope {K : Set V} (hK : IsCompact K) (hdom : K ⊆ directDomain) :
    ∃ C c : ℝ, 0 < C ∧ 0 < c ∧ ∀ x q, q ∈ K → density x q ≤ C*exp (-c*x^2) := by
  obtain ⟨R₀,hR₀⟩ := hK.isBounded.exists_norm_le
  let R := |R₀|+1
  have hR : 0 < R := by dsimp [R]; positivity
  have hS : ∃ d > (0:ℝ), ∀ q ∈ K, d ≤ q 1 := by
    by_cases h : K.Nonempty
    · obtain ⟨q,hq,hmin⟩ := hK.exists_isMinOn h (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousOn
      exact ⟨q 1,hdom hq,fun w hw ↦ hmin hw⟩
    · exact ⟨1,one_pos,fun q hq ↦ (h ⟨q,hq⟩).elim⟩
  obtain ⟨d,hd,hdq⟩ := hS
  let c := 1/(4*R^2)
  let C := exp (logConstant-log d+R^2/(2*R^2))
  refine ⟨C,c,exp_pos _,by dsimp [c]; positivity,?_⟩
  intro x q hq
  have hω : 0 < q 1 := hdom hq
  have hnorm : ‖q‖ ≤ R := by dsimp [R]; linarith [hR₀ q hq,le_abs_self R₀]
  have hq0 := (PiLp.norm_apply_le q 0).trans hnorm
  have hq1 : q 1 ≤ R := (le_abs_self _).trans ((PiLp.norm_apply_le q 1).trans hnorm)
  have hq02 : (q 0)^2 ≤ R^2 := by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg (q 0)) hq0 2
  have hx : x^2/2-R^2 ≤ (x-q 0)^2 := by nlinarith only [hq02,sq_nonneg (x-2*q 0)]
  have htail : c*x^2-R^2/(2*R^2) ≤ ((x-q 0)/q 1)^2/2 := by
    have hω2 : (q 1)^2 ≤ R^2 := pow_le_pow_left₀ hω.le hq1 2
    have hh := div_le_div_of_nonneg_left (sq_nonneg (x-q 0)) (by positivity : 0 < (q 1)^2) hω2
    rw [div_pow]
    have h := div_le_div_of_nonneg_right hx (show 0 ≤ R^2 by positivity)
    have hh' := div_le_div_of_nonneg_right (h.trans hh) (by norm_num : (0:ℝ)≤2)
    convert hh' using 1
    dsimp [c]
    ring
  rw [← exp_log (density_pos x (hdom hq)),← directLogDensity,← exp_add]
  apply exp_le_exp.mpr
  have hh := directLogDensity_upper x (hdom hq)
  have hlog := log_le_log hd (hdq q hq)
  linarith

theorem weighted_gaussian_integrable (c : ℝ) (hc : 0 < c) (k : ℕ) :
    Integrable (fun x : ℝ ↦ (1+x^(2*k))*exp (-c*x^2)) := by
  have h := integrable_rpow_mul_exp_neg_mul_sq hc (s := ((2*k:ℕ):ℝ)) (by linarith [Nat.cast_nonneg (α := ℝ) (2*k)])
  have h' := (integrable_exp_neg_mul_sq hc).add h
  apply h'.congr
  filter_upwards [] with x
  simp only [Real.rpow_natCast,Pi.add_apply]
  ring

theorem power_integrable {p : V} (hp : p ∈ directDomain) (k : ℕ) :
    Integrable (fun x : ℝ ↦ 1+x^(2*k)) (law p) := by
  obtain ⟨C,c,hC,hc,hD⟩ := compact_density_envelope (K := {p}) isCompact_singleton (singleton_subset_iff.mpr hp)
  rw [integrable_law_iff hp]
  apply ((weighted_gaussian_integrable c hc k).const_mul C).mono'
    ((density_measurable p).mul ((continuous_const.add (continuous_id.pow (2*k))).measurable)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖density x p*(1+x^(2*k))‖ ≤ C*((1+x^(2*k))*exp (-c*x^2))
  have hpow : 0 ≤ x^(2*k) := by rw [pow_mul]; positivity
  rw [Real.norm_of_nonneg (mul_nonneg (density_pos x hp).le (by positivity))]
  calc
    _ ≤ (C*exp (-c*x^2))*(1+x^(2*k)) := mul_le_mul_of_nonneg_right (hD x p (mem_singleton _)) (by positivity)
    _ = _ := by ring


theorem mills_atTop : Tendsto millsRatio atTop (𝓝 0) := by
  have hφ : Tendsto φ atTop (𝓝 0) := by
    have h := tendsto_pow_atTop (by decide : (2:ℕ) ≠ 0) (α := ℝ)
    have hh := h.atTop_div_const (by norm_num : (0:ℝ)<2)
    have he := tendsto_exp_neg_atTop_nhds_zero.comp hh
    have hh' := he.const_mul (1/sqrt (2*π))
    convert hh' using 1
    · funext y
      exact phi_formula y
    · simp
  have hh := hφ.div cdf_atTop one_ne_zero
  convert hh using 1
  · rfl
  · simp

theorem mills_negative_ratio : Tendsto (fun y : ℝ ↦ millsRatio (-y)/y) atTop (𝓝 1) := by
  let c := 1/sqrt (2*π)
  have hc : 0 < c := by dsimp [c]; positivity
  have h := (tendsto_const_nhds (x := c)).div mills hc.ne'
  rw [div_self hc.ne'] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with y hy
  dsimp [c]
  rw [millsRatio,phi_formula,neg_sq,exp_neg]
  field_simp [(exp_pos _).ne',(cdf_pos _).ne',hy.ne']

theorem affine_atTop {a : ℝ} (ha : 0 < a) (b : ℝ) :
    Tendsto (fun y : ℝ ↦ a*y+b) atTop atTop :=
  by simpa only [mul_comm,id_eq] using (tendsto_atTop_add_const_right _ b (tendsto_id.atTop_mul_const ha))

theorem affine_div_limit (a b : ℝ) :
    Tendsto (fun y : ℝ ↦ (a*y+b)/y) atTop (𝓝 a) := by
  have h := (tendsto_inv_atTop_zero.const_mul b).const_add a
  simp only [mul_zero,add_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with y hy
  field_simp [hy.ne'] <;> ring

theorem mills_affine_div (a b : ℝ) :
    Tendsto (fun y : ℝ ↦ millsRatio (a*y+b)/y) atTop (𝓝 (max 0 (-a))) := by
  rcases lt_trichotomy a 0 with ha|ha|ha
  · rw [max_eq_right (by linarith)]
    have hu : Tendsto (fun y : ℝ ↦ -a*y-b) atTop atTop :=
      by simpa [sub_eq_add_neg] using affine_atTop (neg_pos.mpr ha) (-b)
    have h := (mills_negative_ratio.comp hu).mul (affine_div_limit (-a) (-b))
    simp only [one_mul] at h
    apply h.congr'
    filter_upwards [hu.eventually_gt_atTop 0,eventually_gt_atTop (0:ℝ)] with y hy hy'
    change millsRatio (-(-a*y-b))/(-a*y-b)*((-a*y+ -b)/y) = _
    rw [show -(-a*y-b) = a*y+b by ring]
    rw [show -a*y + -b = -a*y-b by ring]
    field_simp [hy.ne',hy'.ne']
    exact mul_div_cancel_right₀ _ (by linarith [hy])
  · subst a
    simp only [zero_mul,zero_add,neg_zero,max_self,div_eq_mul_inv]
    simpa using tendsto_inv_atTop_zero.const_mul (millsRatio b)
  · rw [max_eq_left (by linarith)]
    exact (mills_atTop.comp (affine_atTop ha b)).div_atTop tendsto_id

noncomputable def obsScore (x : ℝ) (p : V) : ℝ :=
  -(x-p 0)/(p 1)^2 + p 2/p 1*millsRatio (p 2*((x-p 0)/p 1))

theorem obsScore_deriv (x : ℝ) {p : V} (hp : p ∈ directDomain) :
    HasDerivAt (fun y ↦ directLogDensity y p) (obsScore x p) x := by
  have hω : 0 < p 1 := hp
  have hz := ((hasDerivAt_id x).sub_const (p 0)).div_const (p 1)
  have hu := hz.const_mul (p 2)
  have hlog := ((cdf_hasDerivAt (p 2*((x-p 0)/p 1))).log (cdf_pos _).ne').comp x hu
  have h := (((hz.pow 2).div_const 2).const_sub (logConstant-log (p 1))).add hlog
  convert h using 1
  · funext y
    exact directLogDensity_formula y hp
  · unfold obsScore millsRatio
    norm_num [id_eq]
    field_simp [hω.ne',(cdf_pos _).ne']
    ring

theorem obsScore_tail (p : V) (hp : p ∈ directDomain) (s : ℝ) :
    Tendsto (fun t : ℝ ↦ obsScore (s*t) p/t) atTop
      (𝓝 (-s/(p 1)^2 + p 2/p 1 * max 0 (-(p 2/p 1*s)))) := by
  have hω : 0 < p 1 := hp
  have h := ((affine_div_limit (-s/(p 1)^2) (p 0/(p 1)^2))).add
    ((mills_affine_div (p 2/p 1*s) (-(p 2/p 1*p 0))).const_mul (p 2/p 1))
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with t ht
  unfold obsScore
  rw [show p 2/p 1*s*t+ -(p 2/p 1*p 0) = p 2*((s*t-p 0)/p 1) by ring]
  ring

theorem obs_tail_positive (p : V) (hp : p ∈ directDomain) (ha : 0 ≤ p 2) :
    Tendsto (fun t : ℝ ↦ obsScore t p/t) atTop (𝓝 (-((p 1)^2)⁻¹)) := by
  have h := obsScore_tail p hp 1
  simp only [one_mul,mul_one,max_eq_left (neg_nonpos.mpr (div_nonneg ha hp.le)),mul_zero,add_zero] at h
  -- explicit limit avoids notation ambiguity
  simpa [div_eq_mul_inv] using h

theorem obs_tail_positive_wrong (p : V) (hp : p ∈ directDomain) (ha : p 2 ≤ 0) :
    Tendsto (fun t : ℝ ↦ obsScore t p/t) atTop (𝓝 (-(1+(p 2)^2)/(p 1)^2)) := by
  have h := obsScore_tail p hp 1
  simp only [one_mul,mul_one,max_eq_right (neg_nonneg.mpr (div_nonpos_of_nonpos_of_nonneg ha hp.le))] at h
  convert h using 1
  ring

theorem obs_tail_negative (p : V) (hp : p ∈ directDomain) (ha : p 2 ≤ 0) :
    Tendsto (fun t : ℝ ↦ obsScore (-t) p/t) atTop (𝓝 ((p 1)^2)⁻¹) := by
  have h := obsScore_tail p hp (-1)
  simp only [neg_mul,one_mul,mul_neg,mul_one,neg_neg,max_eq_left (div_nonpos_of_nonpos_of_nonneg ha hp.le),mul_zero,add_zero] at h
  simpa [div_eq_mul_inv] using h

theorem obs_tail_negative_wrong (p : V) (hp : p ∈ directDomain) (ha : 0 ≤ p 2) :
    Tendsto (fun t : ℝ ↦ obsScore (-t) p/t) atTop (𝓝 ((1+(p 2)^2)/(p 1)^2)) := by
  have h := obsScore_tail p hp (-1)
  simp only [neg_mul,one_mul,mul_neg,mul_one,neg_neg,max_eq_right (div_nonneg ha hp.le)] at h
  convert h using 1
  ring


noncomputable def plusRate (p : V) := (1+(min 0 (p 2))^2)/(p 1)^2
noncomputable def minusRate (p : V) := (1+(max 0 (p 2))^2)/(p 1)^2

theorem obs_plusRate (p : V) (hp : p ∈ directDomain) :
    Tendsto (fun t : ℝ ↦ obsScore t p/t) atTop (𝓝 (-plusRate p)) := by
  by_cases ha : 0 ≤ p 2
  · simpa [plusRate,min_eq_left ha,div_eq_mul_inv] using obs_tail_positive p hp ha
  · rw [plusRate,min_eq_right (le_of_not_ge ha),← neg_div]
    exact obs_tail_positive_wrong p hp (le_of_not_ge ha)

theorem obs_minusRate (p : V) (hp : p ∈ directDomain) :
    Tendsto (fun t : ℝ ↦ obsScore (-t) p/t) atTop (𝓝 (minusRate p)) := by
  by_cases ha : 0 ≤ p 2
  · simpa [minusRate,max_eq_right ha] using obs_tail_negative_wrong p hp ha
  · simpa [minusRate,max_eq_left (le_of_not_ge ha),div_eq_mul_inv] using obs_tail_negative p hp (le_of_not_ge ha)

theorem min_rates (p : V) (hp : p ∈ directDomain) :
    min (plusRate p) (minusRate p) = ((p 1)^2)⁻¹ := by
  have hω : 0 < p 1 := hp
  by_cases ha : 0 ≤ p 2
  · have hh : plusRate p ≤ minusRate p := by
      unfold plusRate minusRate
      rw [min_eq_left ha,max_eq_right ha]
      apply div_le_div_of_nonneg_right _ (sq_nonneg _)
      nlinarith
    rw [min_eq_left hh,plusRate,min_eq_left ha]
    simp [div_eq_mul_inv]
  · have hh : minusRate p ≤ plusRate p := by
      unfold plusRate minusRate
      rw [min_eq_right (le_of_not_ge ha),max_eq_left (le_of_not_ge ha)]
      apply div_le_div_of_nonneg_right _ (sq_nonneg _)
      nlinarith
    rw [min_eq_right hh,minusRate,max_eq_left (le_of_not_ge ha)]
    simp [div_eq_mul_inv]

theorem rate_identifies_shape {p q : V} (hp : p ∈ directDomain) (hq : q ∈ directDomain)
    (hplus : plusRate p = plusRate q) (hminus : minusRate p = minusRate q) :
    p 1 = q 1 ∧ p 2 = q 2 := by
  have h := min_rates p hp
  rw [hplus,hminus,min_rates q hq] at h
  have hsq := inv_injective h
  have hωp : 0 < p 1 := hp
  have hωq : 0 < q 1 := hq
  have hs : p 1 = q 1 := (sq_eq_sq₀ hωp.le hωq.le).mp hsq.symm
  refine ⟨hs,?_⟩
  have hpos : max 0 (p 2) = max 0 (q 2) := by
    unfold minusRate at hminus
    rw [hs] at hminus
    have he := (div_left_inj' (pow_ne_zero _ hωq.ne')).mp hminus
    exact (sq_eq_sq₀ (le_max_left _ _) (le_max_left _ _)).mp (by linarith only [he])
  have hneg : min 0 (p 2) = min 0 (q 2) := by
    unfold plusRate at hplus
    rw [hs] at hplus
    have he := (div_left_inj' (pow_ne_zero _ hωq.ne')).mp hplus
    have hsq' : (-min 0 (p 2))^2 = (-min 0 (q 2))^2 := by
      rw [neg_sq,neg_sq]
      linarith only [he]
    have hn := (sq_eq_sq₀ (neg_nonneg.mpr (min_le_left _ _)) (neg_nonneg.mpr (min_le_left _ _))).mp hsq'
    linarith
  have h1 := min_add_max (0:ℝ) (p 2)
  have h2 := min_add_max (0:ℝ) (q 2)
  linarith

theorem favorable_mills {a : ℝ} (ha : a ≠ 0) (b : ℝ) :
    Tendsto (fun t : ℝ ↦ millsRatio (a*(if 0 ≤ a then 1 else -1)*t+b)) atTop (𝓝 0) := by
  have h : 0 < a*(if 0 ≤ a then 1 else -1) := by
    by_cases h : 0 ≤ a
    · simp [h]; exact lt_of_le_of_ne h (Ne.symm ha)
    · simp [h]; linarith
  exact mills_atTop.comp (affine_atTop h b)

theorem location_tail (p : V) (hp : p ∈ directDomain) :
    Tendsto (fun t : ℝ ↦ obsScore ((if 0 ≤ p 2 then 1 else -1)*t) p +
      ((if 0 ≤ p 2 then 1 else -1)*t)/(p 1)^2) atTop (𝓝 (p 0/(p 1)^2)) := by
  have hω : 0 < p 1 := hp
  by_cases ha : p 2 = 0
  · have he : (fun t : ℝ ↦ obsScore ((if 0 ≤ p 2 then 1 else -1)*t) p +
        ((if 0 ≤ p 2 then 1 else -1)*t)/(p 1)^2) = fun _ ↦ p 0/(p 1)^2 := by
      funext t
      simp [obsScore,ha]
      ring
    rw [he]
    exact tendsto_const_nhds
  · have hsign : (0 ≤ p 2/p 1) ↔ 0 ≤ p 2 := by rw [le_div_iff₀ hω,zero_mul]
    have h := favorable_mills (div_ne_zero ha hω.ne') (-(p 2/p 1*p 0))
    simp only [hsign] at h
    have hh := (h.const_mul (p 2/p 1)).const_add (p 0/(p 1)^2)
    simp only [mul_zero,add_zero] at hh
    apply hh.congr'
    filter_upwards [] with t
    unfold obsScore
    rw [show p 2/p 1*(if 0 ≤ p 2 then 1 else -1)*t+ -(p 2/p 1*p 0) =
      p 2*(((if 0 ≤ p 2 then 1 else -1)*t-p 0)/p 1) by ring]
    ring

theorem identifiable {p q : V} (hp : p ∈ directDomain) (hq : q ∈ directDomain)
    (he : ∀ x, directLogDensity x p = directLogDensity x q) : p = q := by
  have hf : (fun x ↦ directLogDensity x p) = fun x ↦ directLogDensity x q := funext he
  have hobs : ∀ x, obsScore x p = obsScore x q := by
    intro x
    rw [← (obsScore_deriv x hp).deriv,hf,(obsScore_deriv x hq).deriv]
  have hplus := tendsto_nhds_unique (obs_plusRate p hp)
    ((obs_plusRate q hq).congr (fun t ↦ by rw [hobs]))
  have hminus := tendsto_nhds_unique (obs_minusRate p hp)
    ((obs_minusRate q hq).congr (fun t ↦ by rw [hobs]))
  obtain ⟨hs,ha⟩ := rate_identifies_shape hp hq (neg_inj.mp hplus) hminus
  have hm := tendsto_nhds_unique (location_tail p hp)
    ((location_tail q hq).congr (fun t ↦ by rw [← ha,← hs,hobs]))
  have hloc : p 0 = q 0 := by
    rw [hs] at hm
    exact (div_left_inj' (pow_ne_zero _ (show 0 < q 1 from hq).ne')).mp hm
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

end Asymptotics.SkewNormalInterior
