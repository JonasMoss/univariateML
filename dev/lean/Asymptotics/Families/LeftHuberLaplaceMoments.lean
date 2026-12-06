module
public import Asymptotics.Families.LeftHuberLaplaceConstant
public import Asymptotics.Families.HuberEndpointConsistency
import all Asymptotics.Families.HuberEndpointConsistency
public import Asymptotics.Families.LeftSmallBumpDrift
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftHuberLaplaceMoments
open HuberLaplaceWindow HuberRegular HuberEndpointConsistency

noncomputable def law : Measure ℝ := chartLaw (0:V)

theorem truth_mem : (0:V)∈chartDomain := by
  constructor <;> norm_num

theorem probability : IsProbabilityMeasure law := chart_probability truth_mem

theorem truth_density (z : ℝ) : chartDensity z (0:V)=exp (-|z|)/2 := by
  unfold chartDensity chartLog
  simp [normExt,lossExt,exp_sub,exp_neg,div_eq_mul_inv,exp_log (by norm_num : 0<(2:ℝ))]
  ring

theorem law_integral (f : ℝ→ℝ) : (∫ z,f z ∂law)=∫ z,exp (-|z|)/2*f z := by
  have hm := (chart_density_continuous truth_mem).measurable.ennreal_ofReal
  unfold law HuberEndpointConsistency.chartLaw
  rw [integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (chart_density_pos _ _).le,smul_eq_mul,truth_density]

theorem bump_continuous {a : ℝ} (ha : 0<a) : Continuous (bump a) := by
  have he : bump a=fun z ↦ (max (a-|z|) 0)^2/(2*a) := by
    funext z
    unfold bump
    by_cases h : |z|≤a
    · rw [if_pos h,max_eq_left (sub_nonneg.mpr h)]
    · rw [if_neg h,max_eq_right (sub_nonpos.mpr (le_of_not_ge h))]
      norm_num
  rw [he]
  fun_prop

theorem unit_pow_integrable {k : ℕ} (hk : 0<k) : Integrable (fun z ↦ bump 1 z^k) := by
  have hi : IntegrableOn (fun _ : ℝ ↦ (1:ℝ)) (Icc (-1:ℝ) 1) volume := integrableOn_const measure_Icc_lt_top.ne
  have hm : Continuous (fun z ↦ bump 1 z^k) := (bump_continuous one_pos).pow k
  have hI : Integrable ((Icc (-1:ℝ) 1).indicator (fun _ : ℝ ↦ (1:ℝ))) volume := (integrable_indicator_iff measurableSet_Icc).mpr hi
  apply hI.mono' hm.aestronglyMeasurable
  apply ae_of_all
  intro z
  rw [Real.norm_of_nonneg (pow_nonneg (bump_nonneg one_pos z) _)]
  by_cases hz : |z|≤1
  · rw [indicator_of_mem (abs_le.mp hz)]
    exact pow_le_one₀ (bump_nonneg one_pos z) ((bump_le_half one_pos z).trans (by norm_num))
  · rw [indicator_of_notMem (fun h ↦ hz (abs_le.mpr h)),bump,if_neg hz,zero_pow hk.ne']

theorem unit_pow_integral {k : ℕ} (hk : 0<k) :
    (∫ z,bump 1 z^k)=2/(2^k*((2*k:ℕ):ℝ)+2^k) := by
  let g (z : ℝ) := bump 1 z^k
  have hi := unit_pow_integrable hk
  have he (z : ℝ) : g (-z)=g z := by simp [g,bump]
  have hhalf := integral_add_compl (s:=Ioi (0:ℝ)) measurableSet_Ioi hi
  rw [compl_Ioi] at hhalf
  have hr := integral_comp_neg_Ioi 0 g
  simp_rw [he,neg_zero] at hr
  have hs : (∫ z in Ioi (0:ℝ),g z)=∫ z in (0:ℝ)..1,((1-z)^2/2)^k := by
    rw [intervalIntegral.integral_of_le zero_le_one,← integral_indicator measurableSet_Ioi,← integral_indicator measurableSet_Ioc]
    congr 1
    funext z
    by_cases hz : 0<z
    · rw [indicator_of_mem hz]
      by_cases h : z≤1
      · rw [indicator_of_mem (show z∈Ioc (0:ℝ) 1 from ⟨hz,h⟩)]
        unfold g bump
        rw [abs_of_pos hz,if_pos h]
        norm_num
      · rw [indicator_of_notMem (show z∉Ioc (0:ℝ) 1 from fun hz ↦ h hz.2)]
        unfold g bump
        rw [abs_of_pos hz,if_neg h,zero_pow hk.ne']
    · rw [indicator_of_notMem hz,indicator_of_notMem (show z∉Ioc (0:ℝ) 1 from fun h ↦ hz h.1)]
  let F (z : ℝ) := -(1-z)^(2*k+1)/(2^k*((2*k:ℕ):ℝ)+2^k)
  have hd (z : ℝ) : HasDerivAt F (((1-z)^2/2)^k) z := by
    have H := ((((hasDerivAt_id z).const_sub 1).pow (2*k+1)).neg).div_const ((2:ℝ)^k*((2*k:ℕ):ℝ)+2^k)
    convert H using 1
    · rfl
    · simp only [Nat.cast_add,Nat.cast_one,Nat.add_sub_cancel,Pi.sub_apply,id_eq]
      rw [div_pow,← pow_mul]
      field_simp
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (f:=F) (fun z _ ↦ hd z) ((show Continuous (fun z : ℝ ↦ ((1-z)^2/2)^k) by fun_prop).intervalIntegrable _ _)] at hs
  change (∫ z,g z)=_
  rw [← hhalf,← hr,hs]
  unfold F
  simp [zero_pow (show 2*k+1≠0 by omega)]
  ring

noncomputable def profile (a : ℝ) (k : ℕ) (u : ℝ) := bump 1 u^k*exp (-a*|u|)

theorem profile_limit {k : ℕ} (hk : 0<k) :
    Tendsto (fun a : ℝ ↦ ∫ u,profile a k u) (𝓝[>] 0) (𝓝 (∫ u,bump 1 u^k)) := by
  have H := tendsto_integral_filter_of_dominated_convergence (l:=𝓝[>] (0:ℝ))
    (fun u ↦ bump 1 u^k)
    (Eventually.of_forall fun a ↦ (show Continuous (profile a k) from ((bump_continuous one_pos).pow k).mul (continuous_exp.comp (continuous_abs.const_mul (-a)))).aestronglyMeasurable)
    (by filter_upwards [self_mem_nhdsWithin] with a ha
        apply ae_of_all; intro u
        unfold profile
        rw [Real.norm_of_nonneg (mul_nonneg (pow_nonneg (bump_nonneg one_pos u) _) (exp_pos _).le)]
        exact mul_le_of_le_one_right (pow_nonneg (bump_nonneg one_pos u) _) (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (show 0≤a from ha.le)) (abs_nonneg _))))
    (unit_pow_integrable hk) (f:=fun u ↦ bump 1 u^k) (ae_of_all _ fun u ↦ by
      have H : ContinuousAt (fun a : ℝ ↦ profile a k u) 0 := by unfold profile; fun_prop
      simpa [profile] using H.tendsto.mono_left (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds))
  exact H

theorem moment_scaling {a : ℝ} (ha : 0<a) (k : ℕ) :
    (∫ z,bump a z^k ∂law)=a^(k+1)/2*(∫ u,profile a k u) := by
  rw [law_integral]
  let f (z : ℝ) := exp (-|z|)/2*bump a z^k
  have H := Measure.integral_comp_mul_left f a
  rw [abs_of_pos (inv_pos.mpr ha)] at H
  have he (u : ℝ) : f (a*u)=a^k/2*profile a k u := by
    unfold f profile
    rw [abs_mul,abs_of_pos ha,bump_scaled ha,mul_pow]
    ring
  simp_rw [he,integral_const_mul] at H
  have H' := congrArg (fun x : ℝ ↦ a*x) H
  simp only [smul_eq_mul] at H'
  rw [← mul_assoc a a⁻¹,mul_inv_cancel₀ ha.ne',one_mul] at H'
  rw [← H']
  change _=_
  rw [pow_succ]
  ring

theorem moment_limit {k : ℕ} (hk : 0<k) :
    Tendsto (fun a : ℝ ↦ (∫ z,bump a z^k ∂law)/a^(k+1))
      (𝓝[>] 0) (𝓝 (1/(2^k*((2*k:ℕ):ℝ)+2^k))) := by
  have H := (profile_limit hk).div_const 2
  rw [unit_pow_integral hk,show 2/(2^k*((2*k:ℕ):ℝ)+2^k)/2=1/(2^k*((2*k:ℕ):ℝ)+2^k) by ring] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin] with a ha
  have ha' : 0<a := ha
  rw [moment_scaling ha']
  field_simp [ha'.ne']

#print axioms moment_limit
end Asymptotics.LeftHuberLaplaceMoments
