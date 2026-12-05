module
public import Asymptotics.Families.GedUniformHeldMoments
public import Asymptotics.Families.Gamma
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Calculus.LHopital

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Twopiece2HeldUniformQuadratic
open GedUniformHeldMoments

noncomputable def K : ℝ := 3*deriv UnivariateML.Gamma.digamma 1/2

theorem K_pos : 0<K := by
  have h := Asymptotics.Gamma.one_lt_shape_mul_digamma_deriv (p:=(1,1)) (by norm_num [UnivariateML.Gamma.domain])
  unfold K
  norm_num at h
  linarith

noncomputable def gainPrime (t : ℝ) :=
  (3*UnivariateML.Gamma.digamma (1+3*t)-3*UnivariateML.Gamma.digamma (1+t))/2

theorem gainPrime_zero : gainPrime 0=0 := by simp [gainPrime]

theorem gain_deriv_pos {t : ℝ} (ht : 0<t) : HasDerivAt gain (gainPrime t) t := by
  have h (k : ℝ) (hk : 0<k) :
      HasDerivAt (fun u : ℝ ↦ log (Gamma (1+k*u)))
        (UnivariateML.Gamma.digamma (1+k*t)*k) t := by
    have hG : HasDerivAt (log ∘ Gamma) (UnivariateML.Gamma.digamma (1+k*t)) (1+k*t) :=
      (Asymptotics.Gamma.analyticAt_logGamma (by positivity)).differentiableAt.hasDerivAt
    simpa [Function.comp_def] using hG.comp t (((hasDerivAt_id t).const_mul k).const_add 1)
  convert ((h 3 (by norm_num)).sub ((h 1 one_pos).const_mul 3)).div_const 2 using 1
  · funext u
    simp [gain]
  · unfold gainPrime
    simp
    ring

theorem gainPrime_derivative : HasDerivAt gainPrime (2*K) 0 := by
  have hD : HasDerivAt UnivariateML.Gamma.digamma (deriv UnivariateML.Gamma.digamma 1) 1 :=
    (Asymptotics.Gamma.analyticAt_logGamma one_pos).deriv.differentiableAt.hasDerivAt
  have h (k : ℝ) : HasDerivAt (fun t : ℝ ↦ UnivariateML.Gamma.digamma (1+k*t))
      (deriv UnivariateML.Gamma.digamma 1*k) 0 := by
    have hD' : HasDerivAt UnivariateML.Gamma.digamma (deriv UnivariateML.Gamma.digamma 1) (1+k*(0:ℝ)) := by simpa using hD
    simpa [Function.comp_def] using hD'.comp 0 (((hasDerivAt_id (0:ℝ)).const_mul k).const_add 1)
  convert (((h 3).const_mul 3).sub ((h 1).const_mul 3)).div_const 2 using 1
  · funext t
    simp [gainPrime]
  · unfold K
    ring

/-- Second-order normalizer gain in the held mean/SD chart; it is
strictly positive, with leading coefficient three-halves times trigamma(1). -/
theorem gain_ratio_two : Tendsto (fun t : ℝ ↦ gain t/t^2) (𝓝[>] 0) (𝓝 K) := by
  have h := gainPrime_derivative.tendsto_slope_zero_right
  have h' : Tendsto (fun t : ℝ ↦ gainPrime t/t) (𝓝[>] 0) (𝓝 (2*K)) := by
    simpa [gainPrime_zero,smul_eq_mul,div_eq_mul_inv,mul_comm] using h
  have hdiv : Tendsto (fun t : ℝ ↦ gainPrime t/(2*t)) (𝓝[>] 0) (𝓝 K) := by
    have hh := h'.div_const 2
    simp only [mul_div_cancel_left₀ _ (by norm_num : (2:ℝ)≠0)] at hh
    refine hh.congr' (Eventually.of_forall fun t ↦ ?_)
    ring
  apply HasDerivAt.lhopital_zero_nhdsGT
    (f':=gainPrime) (g':=fun t : ℝ ↦ 2*t)
  · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
    exact gain_deriv_pos ht
  · exact Eventually.of_forall fun t ↦ by
      simpa using (hasDerivAt_pow 2 t)
  · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
    exact mul_ne_zero (by norm_num) (ne_of_gt ht)
  · simpa [gain_zero] using gain_derivative.continuousAt.tendsto.mono_left nhdsWithin_le_nhds
  · have h : Tendsto (fun t : ℝ ↦ t) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    simpa using h.pow 2
  · exact hdiv


/-- Uniform two-sided quadratic normalizer bound and positive finite
power-cost factors for all sufficiently large fitted shapes. -/
theorem large_shape_bounds :
    ∃ V≥1, ∃ c>0, ∃ C>0, ∀ v≥V,
      K/(2*v^2)≤gain v⁻¹ ∧ gain v⁻¹≤2*K/v^2 ∧
      c≤exp (-(v*widthLog v⁻¹)) ∧ exp (-(v*widthLog v⁻¹))≤C := by
  have hw : Tendsto (fun t : ℝ ↦ widthLog t/t) (𝓝[>] 0) (𝓝 eulerMascheroniConstant) := by
    have h : widthLog 0=0 := by simp [widthLog]
    simpa [h,smul_eq_mul,div_eq_mul_inv,mul_comm] using widthLog_derivative.tendsto_slope_zero_right
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (gain_ratio_two.eventually (Ioo_mem_nhds (by linarith [K_pos] : K/2<K)
      (by linarith [K_pos] : K<2*K)))
  obtain ⟨d,hd,hd'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (hw.eventually (Ioo_mem_nhds (show eulerMascheroniConstant-1<eulerMascheroniConstant by linarith)
      (show eulerMascheroniConstant<eulerMascheroniConstant+1 by linarith)))
  let V := max 1 (max δ⁻¹ d⁻¹)
  refine ⟨V,le_max_left _ _,exp (-(eulerMascheroniConstant+1)),exp_pos _,
    exp (-(eulerMascheroniConstant-1)),exp_pos _,?_⟩
  intro v hv
  have hv1 : 1≤v := (le_max_left _ _).trans hv
  have hvp : 0<v := zero_lt_one.trans_le hv1
  have ht : v⁻¹∈Ioc (0:ℝ) δ := ⟨inv_pos.mpr hvp,by
    have h := inv_anti₀ (inv_pos.mpr hδ) ((le_max_left δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using h⟩
  have hu : v⁻¹∈Ioc (0:ℝ) d := ⟨inv_pos.mpr hvp,by
    have h := inv_anti₀ (inv_pos.mpr hd) ((le_max_right δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using h⟩
  have hg := hδ' ht
  have hw := hd' hu
  change K/2<gain v⁻¹/(v⁻¹)^2 ∧ gain v⁻¹/(v⁻¹)^2<2*K at hg
  change eulerMascheroniConstant-1<widthLog v⁻¹/v⁻¹ ∧ widthLog v⁻¹/v⁻¹<eulerMascheroniConstant+1 at hw
  rw [inv_pow,div_inv_eq_mul] at hg
  rw [div_inv_eq_mul] at hw
  refine ⟨?_,?_,?_,?_⟩
  · apply (div_le_iff₀ (show 0<2*v^2 by positivity)).2
    linarith [hg.1]
  · apply (le_div_iff₀ (sq_pos_of_ne_zero hvp.ne')).2
    exact hg.2.le
  · apply exp_le_exp.mpr
    linarith [hw.2,show v*widthLog v⁻¹=widthLog v⁻¹*v by ring]
  · apply exp_le_exp.mpr
    linarith [hw.1,show v*widthLog v⁻¹=widthLog v⁻¹*v by ring]

end Asymptotics.Twopiece2HeldUniformQuadratic
