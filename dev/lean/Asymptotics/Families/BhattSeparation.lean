module

public import Asymptotics.Families.BhattConfine
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.SkewLSGaussian
open scoped ENNReal

namespace Asymptotics.Bhatt

theorem fitDensity_continuousOn (x : ℝ) : ContinuousOn (fitDensity x) fitDomain := by
  let F (q : Param) (z : ℝ) := φ ((x-q.2.1+q.1*z)/q.2.2)
  have hI : ContinuousOn (fun q : Param ↦ ∫ z in Ioc (-1:ℝ) 1,F q z) fitDomain := by
    intro p hp
    apply tendsto_integral_filter_of_dominated_convergence (fun _ ↦ φ 0)
    · exact Eventually.of_forall fun q ↦ (phi_cont.comp (by fun_prop)).aestronglyMeasurable
    · exact Eventually.of_forall fun q ↦ ae_of_all _ fun z ↦ by
        rw [Real.norm_of_nonneg (phi_pos _).le]
        exact gaussian_peak _
    · exact integrable_const _
    · exact ae_of_all _ fun z ↦ by
        have hc : ContinuousAt (fun q : Param ↦ F q z) p :=
          phi_cont.continuousAt.comp (by fun_prop (disch := exact hp.2.ne'))
        exact hc.continuousWithinAt
  apply ContinuousOn.congr (hI.div (by fun_prop) (fun p hp ↦ mul_ne_zero two_ne_zero hp.2.ne'))
  intro q hq
  rw [fitDensity_average hq,intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1)]
  rfl

theorem fitLog_continuousOn (x : ℝ) : ContinuousOn (fitLog x) fitDomain :=
  (fitDensity_continuousOn x).log (fun p hp ↦ (fitDensity_pos hp x).ne')

theorem fitDensity_continuous {p : Param} (hp : p ∈ fitDomain) : Continuous (fun x ↦ fitDensity x p) := by
  by_cases h : p.1=0
  · simp only [fitDensity,h,ite_true]
    exact (phi_cont.comp (by fun_prop)).div_const _
  · simp only [fitDensity,h,ite_false,density]
    exact ((cdf_continuous.comp (by fun_prop)).sub (cdf_continuous.comp (by fun_prop))).div_const _

theorem fitLog_continuous {p : Param} (hp : p ∈ fitDomain) : Continuous (fun x ↦ fitLog x p) :=
  (fitDensity_continuous hp).log (fun x ↦ (fitDensity_pos hp x).ne')

theorem shifted_square_limit (c s : ℝ) :
    Tendsto (fun x : ℝ ↦ ((x-c)/s)^2/x^2) atTop (𝓝 (s⁻¹^2)) := by
  have h := ((tendsto_inv_atTop_zero.const_mul c).const_sub 1).pow 2
  simp only [mul_zero,sub_zero,one_pow] at h
  have H := h.const_mul (s⁻¹^2)
  simp only [mul_one] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
  field_simp [hx.ne']

theorem fitLog_quadratic_tail {p : Param} (hp : p ∈ fitDomain) :
    Tendsto (fun x : ℝ ↦ fitLog x p/x^2) atTop (𝓝 (-(p.2.2)⁻¹^2/2)) := by
  let C := Real.log (φ 0)-Real.log p.2.2
  have hc : Tendsto (fun x : ℝ ↦ C/x^2) atTop (𝓝 0) := by
    have H := (tendsto_inv_atTop_zero.pow 2).const_mul C
    simpa [div_eq_mul_inv,inv_pow] using H
  have hL := hc.sub ((shifted_square_limit (p.2.1-p.1) p.2.2).div_const 2)
  have hU := hc.sub ((shifted_square_limit (p.2.1+p.1) p.2.2).div_const 2)
  simp only [zero_sub] at hL hU
  have hL' : Tendsto (fun x : ℝ ↦ C/x^2-((x-(p.2.1-p.1))/p.2.2)^2/x^2/2)
      atTop (𝓝 (-(p.2.2)⁻¹^2/2)) := by simpa [neg_div] using hL
  have hU' : Tendsto (fun x : ℝ ↦ C/x^2-((x-(p.2.1+p.1))/p.2.2)^2/x^2/2)
      atTop (𝓝 (-(p.2.2)⁻¹^2/2)) := by simpa [neg_div] using hU
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hL' hU'
  · filter_upwards [eventually_gt_atTop (max 0 (p.2.1+p.1))] with x hx
    have h0 : 0<x := (le_max_left _ _).trans_lt hx
    have hpos : 0≤x-p.2.1 := by linarith [(le_max_right 0 (p.2.1+p.1)).trans_lt hx,hp.1]
    have h := fitLog_lower hp x
    rw [abs_of_nonneg hpos] at h
    have h' := (div_le_div_iff_of_pos_right (sq_pos_of_pos h0)).mpr h
    dsimp [C]
    convert h' using 1 <;> ring
  · filter_upwards [eventually_gt_atTop (max 0 (p.2.1+p.1))] with x hx
    have h0 : 0<x := (le_max_left _ _).trans_lt hx
    have hpos : 0≤x-p.2.1 := by linarith [(le_max_right 0 (p.2.1+p.1)).trans_lt hx,hp.1]
    have hgap : 0≤x-p.2.1-p.1 := by linarith [(le_max_right 0 (p.2.1+p.1)).trans_lt hx]
    have h := fitLog_tail_bound hp x
    rw [abs_of_nonneg hpos,max_eq_left hgap] at h
    have h' := (div_le_div_iff_of_pos_right (sq_pos_of_pos h0)).mpr h
    dsimp [C]
    convert h' using 1 <;> ring

/-- Lower bound using a small piece of the latent uniform interval
adjacent to its right-hand location endpoint. -/
theorem fitDensity_endpoint_lower {p : Param} (hp : p ∈ fitDomain) {x ε : ℝ}
    (hx : p.2.1+p.1≤x) (hε : 0<ε) (hε' : ε≤2) :
    (ε*φ 0)/(2*p.2.2)*Real.exp (-((x-p.2.1-p.1+p.1*ε)/p.2.2)^2/2) ≤ fitDensity x p := by
  let f (z : ℝ) := φ ((x-p.2.1+p.1*z)/p.2.2)
  let M := φ 0*Real.exp (-((x-p.2.1-p.1+p.1*ε)/p.2.2)^2/2)
  have hc : Continuous f := phi_cont.comp (by fun_prop)
  have hbound (z : ℝ) (hz : z ∈ Icc (-1:ℝ) (-1+ε)) : M≤f z := by
    have h0 : 0≤x-p.2.1+p.1*z := by
      have h := mul_le_mul_of_nonneg_left hz.1 hp.1
      linarith
    have h1 : x-p.2.1+p.1*z≤x-p.2.1-p.1+p.1*ε := by
      have h := mul_le_mul_of_nonneg_left hz.2 hp.1
      linarith
    have hs := pow_le_pow_left₀ (div_nonneg h0 hp.2.le)
      ((div_le_div_iff_of_pos_right hp.2).mpr h1) 2
    unfold M f
    rw [phi_formula 0,phi_formula]
    simp only [zero_pow (by decide : (2:ℕ)≠0),zero_div,neg_zero,Real.exp_zero,mul_one]
    exact mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr (by linarith)) (by positivity)
  have h := intervalIntegral.integral_mono_on (μ:=volume) (show (-1:ℝ)≤ -1+ε by linarith)
    (continuous_const.intervalIntegrable _ _) (hc.intervalIntegrable _ _) hbound
  rw [intervalIntegral.integral_const,smul_eq_mul,show -1+ε-(-1)=ε by ring] at h
  have hsub : (∫ z in (-1:ℝ)..(-1+ε), f z) ≤ ∫ z in (-1:ℝ)..1, f z := by
    rw [intervalIntegral.integral_of_le (by linarith : (-1:ℝ)≤ -1+ε),
      intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1)]
    apply setIntegral_mono_set (hc.integrableOn_Ioc) (ae_of_all _ fun z ↦ (phi_pos _).le)
    exact ae_of_all _ fun z hz ↦ Ioc_subset_Ioc_right (by linarith : -1+ε≤(1:ℝ)) hz
  rw [fitDensity_average hp]
  apply (le_div_iff₀ (show 0<2*p.2.2 by have hs:=hp.2; positivity)).mpr
  have he : ε*φ 0/(2*p.2.2)*Real.exp (-((x-p.2.1-p.1+p.1*ε)/p.2.2)^2/2)*(2*p.2.2)=ε*M := by
    dsimp [M]
    field_simp [hp.2.ne'] <;> ring
  rw [he]
  exact h.trans hsub

theorem fitLog_endpoint_lower {p : Param} (hp : p ∈ fitDomain) {x ε : ℝ}
    (hx : p.2.1+p.1≤x) (hε : 0<ε) (hε' : ε≤2) :
    Real.log (ε*φ 0/(2*p.2.2))-((x-p.2.1-p.1+p.1*ε)/p.2.2)^2/2 ≤ fitLog x p := by
  have hC : 0<ε*φ 0/(2*p.2.2) := div_pos (mul_pos hε (phi_pos 0)) (mul_pos two_pos hp.2)
  have h := Real.log_le_log (mul_pos hC (Real.exp_pos _))
    (fitDensity_endpoint_lower hp hx hε hε')
  rw [Real.log_mul hC.ne' (Real.exp_pos _).ne',Real.log_exp] at h
  change _ ≤ Real.log (fitDensity x p)
  linarith

/-- Equal log densities and equal Gaussian scales imply equal right
locations, by comparing the strict tail exponents. -/
theorem right_endpoint_le {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain)
    (hs : p.2.2=q.2.2) (he : ∀ x, fitLog x p=fitLog x q) :
    p.2.1+p.1≤q.2.1+q.1 := by
  by_contra! h
  let ε := min 1 ((p.2.1+p.1-(q.2.1+q.1))/(2*(p.1+1)))
  have ha : 0≤p.1 := hp.1
  have hε : 0<ε := lt_min one_pos (div_pos (by linarith) (by positivity))
  have hε' : ε≤2 := (min_le_left _ _).trans (by norm_num)
  have hεa : ε*p.1 < p.2.1+p.1-(q.2.1+q.1) := by
    have hh := (le_div_iff₀ (show 0<2*(p.1+1) by positivity)).mp
      (min_le_right 1 ((p.2.1+p.1-(q.2.1+q.1))/(2*(p.1+1))))
    nlinarith
  let r := p.2.1+p.1-p.1*ε
  let t := q.2.1+q.1
  have hrt : t<r := by dsimp [r,t]; linarith
  let C := Real.log (φ 0)-Real.log q.2.2-Real.log (ε*φ 0/(2*p.2.2))
  have hineq : ∀ x ≥ max (p.2.1+p.1) (q.2.1+q.1),
      (r-t)*2*x ≤ 2*q.2.2^2*C+r^2-t^2 := by
    intro x hx
    have hxp : p.2.1+p.1≤x := (le_max_left _ _).trans hx
    have hxq : q.2.1+q.1≤x := (le_max_right _ _).trans hx
    have hpos : 0≤x-q.2.1 := by linarith [hq.1]
    have hgap : 0≤x-q.2.1-q.1 := by linarith
    have hL := fitLog_endpoint_lower hp hxp hε hε'
    have hU := fitLog_tail_bound hq x
    rw [abs_of_nonneg hpos,max_eq_left hgap] at hU
    rw [he x,hs] at hL
    have h' : ((x-t)/q.2.2)^2/2-((x-r)/q.2.2)^2/2≤C := by
      rw [show x-p.2.1-p.1+p.1*ε=x-r by dsimp [r]; ring] at hL
      rw [show x-q.2.1-q.1=x-t by dsimp [t]; ring] at hU
      dsimp [C]
      rw [hs]
      linarith
    rw [div_pow,div_pow] at h'
    have H : (x-t)^2-(x-r)^2 ≤ 2*q.2.2^2*C := by
      have H : ((x-t)^2-(x-r)^2)/(2*q.2.2^2) ≤ C := by
        convert h' using 1 <;> ring
      have H' := (div_le_iff₀ (show 0<2*q.2.2^2 by have h:=hq.2; positivity)).mp H
      simpa [mul_comm] using H' 
    nlinarith
  obtain ⟨x,hx⟩ := exists_gt (max (max (p.2.1+p.1) (q.2.1+q.1))
    ((2*q.2.2^2*C+r^2-t^2)/(2*(r-t))))
  have h1 := hineq x ((le_max_left _ _).trans hx.le)
  have h2 := (div_lt_iff₀ (show 0<2*(r-t) by linarith)).mp ((le_max_right _ _).trans_lt hx)
  nlinarith

theorem reflect_mem {p : Param} (hp : p ∈ fitDomain) : (p.1,-p.2.1,p.2.2) ∈ fitDomain := hp

theorem fitLog_reflect (p : Param) (x : ℝ) :
    fitLog x (p.1,-p.2.1,p.2.2)=fitLog (-x) p := by
  unfold fitLog fitDensity density
  by_cases h : p.1=0
  · simp only [h,ite_true]
    congr 2
    rw [show (x- -p.2.1)/p.2.2=-((-x-p.2.1)/p.2.2) by ring,phi_formula,phi_formula,neg_sq]
  · simp only [h,ite_false]
    congr 2
    rw [show (x- -p.2.1+p.1)/p.2.2=-((-x-p.2.1-p.1)/p.2.2) by ring,
      show (x- -p.2.1-p.1)/p.2.2=-((-x-p.2.1+p.1)/p.2.2) by ring,cdf_reflect,cdf_reflect]
    ring

theorem fitLog_identifiable {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain)
    (he : ∀ x, fitLog x p=fitLog x q) : p=q := by
  have hE : (fun x ↦ fitLog x p/x^2) =ᶠ[atTop] (fun x ↦ fitLog x q/x^2) :=
    Eventually.of_forall fun x ↦ by simp [he]
  have h := tendsto_nhds_unique ((fitLog_quadratic_tail hp).congr' hE) (fitLog_quadratic_tail hq)
  have hs' : (p.2.2)⁻¹=(q.2.2)⁻¹ := by
    apply (sq_eq_sq₀ (inv_nonneg.mpr hp.2.le) (inv_nonneg.mpr hq.2.le)).mp
    linarith
  have hs : p.2.2=q.2.2 := inv_injective hs'
  have hR := le_antisymm (right_endpoint_le hp hq hs he)
    (right_endpoint_le hq hp hs.symm (fun x ↦ (he x).symm))
  have hr : ∀ x, fitLog x (p.1,-p.2.1,p.2.2)=fitLog x (q.1,-q.2.1,q.2.2) := by
    intro x
    rw [fitLog_reflect,fitLog_reflect,he]
  have hL := le_antisymm (right_endpoint_le (reflect_mem hp) (reflect_mem hq) hs hr)
    (right_endpoint_le (reflect_mem hq) (reflect_mem hp) hs.symm (fun x ↦ (hr x).symm))
  change -p.2.1+p.1= -q.2.1+q.1 at hL
  exact Prod.ext (by linarith) (Prod.ext (by linarith) hs)

theorem likelihood_ratio_integral {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain) :
    Integrable (fun x ↦ Real.exp (fitLog x q-fitLog x p)) (law p) ∧
      (∫ x,Real.exp (fitLog x q-fitLog x p) ∂law p) = 1 := by
  have hm := (measurable_fitDensity p).ennreal_ofReal
  have hmul : (fun x ↦ (ENNReal.ofReal (fitDensity x p)).toReal •
      Real.exp (fitLog x q-fitLog x p)) = fun x ↦ fitDensity x q := by
    funext x
    rw [ENNReal.toReal_ofReal (fitDensity_pos hp x).le,smul_eq_mul,Real.exp_sub]
    unfold fitLog
    rw [Real.exp_log (fitDensity_pos hq x),Real.exp_log (fitDensity_pos hp x)]
    field_simp [(fitDensity_pos hp x).ne']
  have hi : Integrable (fun x ↦ fitDensity x q) volume := by
    let C := φ 0 / q.2.2 * Real.exp ((|q.2.1|+q.1)^2/(2*q.2.2^2))
    have hb : 0 < (4*q.2.2^2)⁻¹ := by have hs := hq.2; positivity
    refine ((integrable_exp_neg_mul_sq hb).const_mul C).mono' (measurable_fitDensity q).aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ by rw [Real.norm_of_nonneg (fitDensity_pos hq x).le]; exact gaussian_envelope hq x
  constructor
  · rw [law,integrable_withDensity_iff_integrable_smul' hm
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),hmul]
    exact hi
  · rw [law,integral_withDensity_eq_integral_toReal_smul hm
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),hmul]
    have h := density_lintegral hq
    rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦ (fitDensity_pos hq x).le)] at h
    exact (ENNReal.ofReal_eq_one.mp h)

theorem expected_fitLog_lt {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain) (hne : q ≠ p) :
    (∫ x,fitLog x q ∂law p) < ∫ x,fitLog x p ∂law p := by
  let := law_probability hp
  let L (x : ℝ) := fitLog x q-fitLog x p
  let U (x : ℝ) := Real.exp (L x)-1-L x
  have hL : Integrable L (law p) := (fitLog_integrable hp hq).sub (fitLog_integrable hp hp)
  have hr := likelihood_ratio_integral hp hq
  have hU : Integrable U (law p) := (hr.1.sub (integrable_const _)).sub hL
  have hUnn (x : ℝ) : 0 ≤ U x := by
    have h := Real.log_le_sub_one_of_pos (Real.exp_pos (L x))
    rw [Real.log_exp] at h
    dsimp [U]; linarith
  have hUint : (∫ x,U x ∂law p) =
      (∫ x,fitLog x p ∂law p) - ∫ x,fitLog x q ∂law p := by
    have hA : Integrable (fun x ↦ Real.exp (L x)-1) (law p) :=
      hr.1.sub (integrable_const (1:ℝ))
    calc
      (∫ x,U x ∂law p) = (∫ x,Real.exp (L x)-1 ∂law p) - ∫ x,L x ∂law p :=
        integral_sub hA hL
      _ = _ := by
        have he : (∫ x,Real.exp (L x)-1 ∂law p) =
            (∫ x,Real.exp (L x) ∂law p) - ∫ _ : ℝ,(1:ℝ) ∂law p :=
          integral_sub hr.1 (integrable_const (1:ℝ))
        have hl : (∫ x,L x ∂law p) =
            (∫ x,fitLog x q ∂law p) - ∫ x,fitLog x p ∂law p :=
          integral_sub (fitLog_integrable hp hq) (fitLog_integrable hp hp)
        rw [he,hl]
        change (∫ x,Real.exp (fitLog x q-fitLog x p) ∂law p) - _ - _ = _
        simp [hr.2]
  have hpos : 0 < ∫ x,U x ∂law p := by
    apply lt_of_le_of_ne' (integral_nonneg hUnn)
    intro hzero
    have hae := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hUnn) hU).mp hzero
    have hEq : (fun x ↦ fitLog x q) =ᵐ[law p] (fun x ↦ fitLog x p) := by
      filter_upwards [hae] with x hx
      by_contra hne'
      have hz : L x ≠ 0 := sub_ne_zero.mpr hne'
      have he : Real.exp (L x) ≠ 1 := by simpa using hz
      have hh := Real.log_lt_sub_one_of_pos (Real.exp_pos (L x)) he
      rw [Real.log_exp] at hh
      change U x = 0 at hx
      dsimp [U] at hx
      linarith
    have hac : volume ≪ law p := by
      unfold law
      apply withDensity_absolutelyContinuous' (measurable_fitDensity p).ennreal_ofReal.aemeasurable
      exact ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (fitDensity_pos hp x)).ne'
    have heq : (fun x ↦ fitLog x q) =ᵐ[volume.restrict (univ:Set ℝ)] (fun x ↦ fitLog x p) := by
      simpa using hac.ae_eq hEq
    have he := Measure.eqOn_open_of_ae_eq heq isOpen_univ
      (fitLog_continuous hq).continuousOn (fitLog_continuous hp).continuousOn
    exact hne (fitLog_identifiable hq hp (fun x ↦ he (mem_univ x)))
  rw [hUint] at hpos
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_separation {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) {K : Set Param} (hK : IsCompact K) (hdom : K ⊆ fitDomain)
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ > 0, Excludes P (meanGap s fitLog p) (K ∩ {q | ε≤dist q p}) δ := by
  let := law_probability hp
  have hA : IsCompact (K ∩ {q | ε≤dist q p}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  apply compact_excludes_of_continuous s hA inter_subset_left (by simp [hε.not_ge])
    (measurable_fitDensity p).log (fitLog_integrable hp hp)
    (fun q _ ↦ (measurable_fitDensity q).log) (fun q hq ↦ fitLog_integrable hp (hdom hq))
    (fun x ↦ (fitLog_continuousOn x).mono hdom) ?_ ?_
  · intro z hz
    let W := {q : Param | z.2.2/2 < q.2.2}
    have hzpos : 0<z.2.2 := (hdom hz).2
    refine ⟨W,fun _ ↦ Real.log (φ 0/(z.2.2/2)),isOpen_lt continuous_const continuous_snd.snd,
      by dsimp [W]; linarith,integrable_const _,?_⟩
    exact ae_of_all _ fun x q hq ↦ by
      apply Real.log_le_log (fitDensity_pos (hdom hq.1) x)
      exact (fitDensity_scale_bound (hdom hq.1) x).trans
        (div_le_div_of_nonneg_left (phi_pos 0).le (by positivity) hq.2.le)
  · exact fun q hq hne ↦ expected_fitLog_lt hp (hdom hq) hne

theorem full_domain_excludes {p : Param} (hp : p ∈ fitDomain) (s : IIDSample P (law p))
    {ε : ℝ} (hε : 0<ε) :
    ∃ δ > 0, Excludes P (meanGap s fitLog p) (fitDomain ∩ {q | ε≤dist q p}) δ := by
  obtain ⟨K,hK,hdom,δ,hδ,hconf⟩ := compact_confinement hp s
  obtain ⟨d,hd,hsep⟩ := compact_separation hp s hK hdom hε
  refine ⟨min δ d,lt_min hδ hd,(hconf.union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : q ∈ K
  · exact Or.inr ⟨h,hq.2⟩
  · exact Or.inl ⟨hq.1,h⟩

theorem consistent_of_gap {p : Param} (hp : p ∈ fitDomain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ fitDomain ∧
      meanGap s fitLog p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=fitDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes hp s hε

end Asymptotics.Bhatt

end
