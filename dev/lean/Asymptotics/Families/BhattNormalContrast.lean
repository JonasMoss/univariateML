module
public import Asymptotics.Families.BhattNormalConsistency
public import Asymptotics.Families.BhattEnvelopes
public import Asymptotics.Face.StudentT
import Mathlib.Analysis.Calculus.ParametricIntervalIntegral
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Analysis.Calculus.Taylor

set_option linter.style.header false

public section
open Real Set MeasureTheory Filter Topology ProbabilityTheory UnivariateML.SkewLSGaussian
open scoped ContDiff ENNReal NNReal
namespace Asymptotics.BhattNormalContrast
open Asymptotics.Bhatt

/-- Exact normal-seam density ratio, in dimensionless width and residual.
The integral has fixed limits even at zero width. -/
theorem normal_ratio_integral {a m s : ℝ} (ha : 0≤a) (hs : 0<s) (x : ℝ) :
    fitDensity x (a,m,s) / fitDensity x (0,m,s) =
      (∫ u in (-1:ℝ)..1,
        exp (-((x-m)/s)*(a/s)*u-(a/s)^2*u^2/2))/2 := by
  rw [fitDensity_average (show (a,m,s)∈fitDomain from ⟨ha,hs⟩)]
  have hbase : fitDensity x (0,m,s)=φ ((x-m)/s)/s := by simp [fitDensity]
  rw [hbase]
  have he (u : ℝ) :
      φ ((x-m+a*u)/s)=φ ((x-m)/s)*
        exp (-((x-m)/s)*(a/s)*u-(a/s)^2*u^2/2) := by
    rw [phi_formula,phi_formula,mul_assoc,←exp_add]
    congr 1
    congr 1
    ring
  simp_rw [he]
  rw [intervalIntegral.integral_const_mul]
  field_simp [(phi_pos ((x-m)/s)).ne',hs.ne']

/-- The normal-member density is exactly the Gaussian density in the
held-location and held-scale slice, including the seam point itself. -/
theorem normal_member (m s x : ℝ) :
    fitDensity x (0,m,s)=φ ((x-m)/s)/s := by simp [fitDensity]

noncomputable def kernel (z t u : ℝ) := exp (-z*t*u-t^2*u^2/2)
noncomputable def kernelD (z t u : ℝ) := (-z*u-t*u^2)*kernel z t u
noncomputable def kernelDD (z t u : ℝ) :=
  ((-z*u-t*u^2)^2-u^2)*kernel z t u

theorem kernel_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernel z v u) (kernelD z t u) t := by
  have h := ((((hasDerivAt_id t).const_mul (-z)).mul_const u).sub
    (((hasDerivAt_id t).pow 2).mul_const (u^2/2))).exp
  convert h using 1
  · funext v
    simp only [Pi.pow_apply,Pi.sub_apply,id_eq]
    unfold kernel
    congr 1
    ring
  · unfold kernelD kernel
    simp only [Pi.pow_apply,Pi.sub_apply,id_eq]
    norm_num
    rw [show -(z*t*u)-t^2*(u^2/2) = -(z*t*u)-t^2*u^2/2 by ring]
    ring

theorem kernelD_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernelD z v u) (kernelDD z t u) t := by
  have h := ((hasDerivAt_const t (-z*u)).sub ((hasDerivAt_id t).mul_const (u^2))).mul
    (kernel_deriv z t u)
  convert h using 1
  · rfl
  · unfold kernelDD kernelD
    simp only [Pi.pow_apply, Pi.sub_apply,id_eq]
    ring

private theorem differentiate_average {F G : ℝ→ℝ→ℝ}
    (hF : Continuous (fun p : ℝ×ℝ ↦ F p.1 p.2))
    (hG : Continuous (fun p : ℝ×ℝ ↦ G p.1 p.2))
    (hD : ∀ t u, HasDerivAt (fun v ↦ F v u) (G t u) t) (t : ℝ) :
    HasDerivAt (fun v ↦ (∫ u in (-1:ℝ)..1,F v u)/2)
      ((∫ u in (-1:ℝ)..1,G t u)/2) t := by
  obtain ⟨C,hC⟩ := (isCompact_Icc.prod isCompact_Icc :
    IsCompact (Icc (t-1) (t+1) ×ˢ Icc (-1:ℝ) 1)).exists_bound_of_continuousOn hG.continuousOn
  have hFc (v : ℝ) : Continuous (F v) := hF.comp (continuous_const.prodMk continuous_id)
  have hGc (v : ℝ) : Continuous (G v) := hG.comp (continuous_const.prodMk continuous_id)
  apply HasDerivAt.div_const
  apply (intervalIntegral.hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (μ:=volume) (s:=Ioo (t-1) (t+1)) (bound:=fun _ ↦ C)
    (Ioo_mem_nhds (by linarith) (by linarith))
    (Eventually.of_forall fun v ↦ (hFc v).aestronglyMeasurable)
    ((hFc t).intervalIntegrable _ _) (hGc t).aestronglyMeasurable
    ?_ intervalIntegrable_const ?_).2
  · filter_upwards [] with u hu v hv
    apply hC (x := (v,u))
    exact ⟨Ioo_subset_Icc_self hv,by
      rw [uIoc_of_le (by norm_num : (-1:ℝ)≤1)] at hu
      exact ⟨hu.1.le,hu.2⟩⟩
  · exact ae_of_all _ fun u _ v _ ↦ hD v u

noncomputable def average (z t : ℝ) := (∫ u in (-1:ℝ)..1,kernel z t u)/2
noncomputable def averageD (z t : ℝ) := (∫ u in (-1:ℝ)..1,kernelD z t u)/2

theorem average_deriv (z t : ℝ) :
    HasDerivAt (average z) (averageD z t) t := by
  exact differentiate_average (by unfold kernel; fun_prop)
    (by unfold kernelD kernel; fun_prop) (kernel_deriv z) t

/-- At the normal seam the first derivative vanishes. The second
derivative is the scale score divided by three, giving the a² chart
and the variance confounding in the free-scale regime. -/
theorem average_normal_derivatives (z : ℝ) :
    HasDerivAt (average z) 0 0 ∧
    HasDerivAt (averageD z) ((z^2-1)/3) 0 := by
  constructor
  · have h := average_deriv z 0
    have he : averageD z 0 = 0 := by
      unfold averageD
      have hf : kernelD z 0 = fun u ↦ -z*u := by
        funext u
        simp [kernelD,kernel]
      rw [hf,intervalIntegral.integral_const_mul]
      have hp : (∫ u : ℝ in (-1:ℝ)..1,u)=0 := by
        simpa using (show (∫ u : ℝ in (-1:ℝ)..1,u^1)=0 by rw [integral_pow]; norm_num)
      rw [hp]
      ring
    rwa [he] at h
  · have h := differentiate_average (F:=kernelD z) (G:=kernelDD z)
      (by unfold kernelD kernel; fun_prop)
      (by unfold kernelDD kernel; fun_prop) (kernelD_deriv z) 0
    have he : kernelDD z 0 = fun u ↦ (z^2-1)*u^2 := by
      funext u
      unfold kernelDD kernel
      simp [kernelDD,kernel]
      ring
    rw [he,intervalIntegral.integral_const_mul,integral_pow] at h
    norm_num at h
    convert h using 1 <;> first | rfl | ring

noncomputable def kernelDDD (z t u : ℝ) :=
  ((-z*u-t*u^2)^3-3*u^2*(-z*u-t*u^2))*kernel z t u
noncomputable def kernelDDDD (z t u : ℝ) :=
  ((-z*u-t*u^2)^4-6*u^2*(-z*u-t*u^2)^2+3*u^4)*kernel z t u

theorem kernelDD_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernelDD z v u) (kernelDDD z t u) t := by
  have ha := (hasDerivAt_const t (-z*u)).sub ((hasDerivAt_id t).mul_const (u^2))
  have h := ((ha.pow 2).sub_const (u^2)).mul (kernel_deriv z t u)
  convert h using 1
  · rfl
  · unfold kernelDDD kernelD
    simp only [Pi.pow_apply, Pi.sub_apply, id_eq]
    ring

theorem kernelDDD_deriv (z t u : ℝ) :
    HasDerivAt (fun v ↦ kernelDDD z v u) (kernelDDDD z t u) t := by
  have ha := (hasDerivAt_const t (-z*u)).sub ((hasDerivAt_id t).mul_const (u^2))
  have h := ((ha.pow 3).sub (ha.const_mul (3*u^2))).mul (kernel_deriv z t u)
  convert h using 1
  · rfl
  · unfold kernelDDDD kernelD
    simp only [Pi.pow_apply, Pi.sub_apply,id_eq]
    ring

noncomputable def averageDD (z t : ℝ) := (∫ u in (-1:ℝ)..1,kernelDD z t u)/2
noncomputable def averageDDD (z t : ℝ) := (∫ u in (-1:ℝ)..1,kernelDDD z t u)/2

theorem averageD_deriv (z t : ℝ) :
    HasDerivAt (averageD z) (averageDD z t) t :=
  differentiate_average (by unfold kernelD kernel; fun_prop)
    (by unfold kernelDD kernel; fun_prop) (kernelD_deriv z) t

theorem averageDD_deriv (z t : ℝ) :
    HasDerivAt (averageDD z) (averageDDD z t) t :=
  differentiate_average (by unfold kernelDD kernel; fun_prop)
    (by unfold kernelDDD kernel; fun_prop) (kernelDD_deriv z) t

/-- Fourth derivative of the actual normal-width density ratio. The
Hermite polynomial here is the residual quartic after projecting
out the Gaussian variance direction. -/
theorem average_fourth_at_normal (z : ℝ) :
    HasDerivAt (averageDDD z) ((z^4-6*z^2+3)/5) 0 := by
  have h := differentiate_average (F:=kernelDDD z) (G:=kernelDDDD z)
      (by unfold kernelDDD kernel; fun_prop)
      (by unfold kernelDDDD kernel; fun_prop) (kernelDDD_deriv z) 0
  have he : kernelDDDD z 0 = fun u ↦ (z^4-6*z^2+3)*u^4 := by
    funext u
    simp [kernelDDDD,kernel]
    ring
  rw [he,intervalIntegral.integral_const_mul,integral_pow] at h
  norm_num at h
  convert h using 1 <;> first | rfl | ring

theorem average_zero (z : ℝ) : average z 0=1 := by
  unfold average kernel
  simp

theorem average_contDiff_two (z : ℝ) : ContDiff ℝ 2 (average z) := by
  have hd : deriv (average z)=averageD z := funext fun t ↦ (average_deriv z t).deriv
  have hdD : deriv (averageD z)=averageDD z := funext fun t ↦ (averageD_deriv z t).deriv
  have hC : Continuous (averageDD z) := continuous_iff_continuousAt.mpr fun t ↦
    (averageDD_deriv z t).continuousAt
  have hD : ContDiff ℝ 1 (averageD z) := by
    rw [show (1:ℕ∞ω)=0+1 by rfl,contDiff_succ_iff_deriv,hdD]
    refine ⟨fun t ↦ (averageD_deriv z t).differentiableAt,by simp,?_⟩
    exact contDiff_zero.mpr hC
  rw [show (2:ℕ∞ω)=1+1 by rfl,contDiff_succ_iff_deriv,hd]
  exact ⟨fun t ↦ (average_deriv z t).differentiableAt,by simp,hD⟩

/-- Pointwise expansion in the actual squared dimensionless width,
without an assumed smooth extension in this chart. -/
theorem squared_width_coefficient (z : ℝ) :
    Tendsto (fun t : ℝ ↦ (average z t-1)/t^2) (𝓝[>] 0) (𝓝 ((z^2-1)/6)) := by
  obtain ⟨hd,hdd⟩ := average_normal_derivatives z
  have hDeriv : deriv (average z)=averageD z := funext fun t ↦ (average_deriv z t).deriv
  have h2 : iteratedDeriv 2 (average z) 0 = (z^2-1)/3 := by
    rw [iteratedDeriv_succ',iteratedDeriv_one,hDeriv,hdd.deriv]
  have hP (t : ℝ) : taylorWithinEval (average z) 2 univ 0 t=1+t^2*(z^2-1)/6 := by
    rw [taylor_within_apply]
    norm_num [Finset.sum_range_succ,iteratedDerivWithin_univ,iteratedDeriv_one,hd.deriv,h2,
      average_zero,smul_eq_mul]
    ring
  have h := Real.taylor_tendsto (n:=2) (x₀:=0) convex_univ (mem_univ 0)
    (average_contDiff_two z).contDiffOn
  simp only [nhdsWithin_univ,sub_zero,hP] at h
  have h' := h.mono_left (nhdsWithin_le_nhds : 𝓝[>] (0:ℝ)≤𝓝 0)
  have hsum := h'.const_add ((z^2-1)/6)
  rw [add_zero] at hsum
  apply hsum.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
  have ht0 : t≠0 := ne_of_gt ht
  field_simp [ht0]
  ring

/-- Normal-member density ratio in the reported half-width coordinate
has the squared-width score, including physical scale conversion. -/
theorem reported_squared_width_density_coefficient {s : ℝ} (hs : 0<s) (m x : ℝ) :
    Tendsto (fun a : ℝ ↦ (fitDensity x (a,m,s)/fitDensity x (0,m,s)-1)/a^2)
      (𝓝[>] 0) (𝓝 ((((x-m)/s)^2-1)/(6*s^2))) := by
  let z := (x-m)/s
  have hscale : Tendsto (fun a : ℝ ↦ a/s) (𝓝[>] 0) (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_,?_⟩
    · have h : Tendsto (fun a : ℝ ↦ a/s) (𝓝 0) (𝓝 0) := by
        simpa using (tendsto_id.div_const s : Tendsto (fun a : ℝ ↦ a/s) (𝓝 0) (𝓝 (0/s)))
      exact h.mono_left nhdsWithin_le_nhds
    · filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with a ha
      exact div_pos ha hs
  have h := ((squared_width_coefficient z).comp hscale).div_const (s^2)
  have he : (z^2-1)/6/s^2=(z^2-1)/(6*s^2) := by ring
  rw [he] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with a ha
  have ha0 : 0<a := ha
  rw [normal_ratio_integral ha0.le hs]
  change ((average z (a/s)-1)/(a/s)^2)/s^2=(average z (a/s)-1)/a^2
  field_simp [hs.ne',ha0.ne']

theorem standard_normal_law : law (0,0,1) = gaussianReal 0 1 := by
  rw [gaussianReal_of_var_ne_zero 0 one_ne_zero,law]
  congr 1
  funext x
  rw [normal_member,gaussianPDF,gaussianPDFReal,phi_formula]
  simp [one_div]
  congr 2
  ring

noncomputable def widthSqScore (x : ℝ) := (x^2-1)/6

/-- Information at the standard normal truth in the squared physical
half-width direction (held location and scale). -/
theorem widthSq_moments :
    MemLp widthSqScore 2 (law (0,0,1)) ∧
    (∫ x,widthSqScore x ∂law (0,0,1))=0 ∧
    Var[widthSqScore;law (0,0,1)]=1/18 := by
  rw [standard_normal_law]
  have h2 := Face.StudentT.gaussian_power_integrable 2
  have h4 := Face.StudentT.gaussian_power_integrable 4
  obtain ⟨m2,m4,_,_⟩ := Face.StudentT.gaussian_even_moments
  have hmean : (∫ x,widthSqScore x ∂gaussianReal 0 1)=0 := by
    unfold widthSqScore
    rw [integral_div,integral_sub h2 (integrable_const _),m2,integral_const]
    norm_num
  have hs : (∫ x,(widthSqScore x)^2 ∂gaussianReal 0 1)=1/18 := by
    have he : (fun x ↦ (widthSqScore x)^2)=fun x ↦ (x^4-2*x^2+1)/36 := by
      funext x; unfold widthSqScore; ring
    rw [he,integral_div]
    have hi : Integrable (fun x : ℝ ↦ x^4-2*x^2) (gaussianReal 0 1) := h4.sub (h2.const_mul 2)
    have hj : Integrable (fun x : ℝ ↦ 2*x^2) (gaussianReal 0 1) := h2.const_mul 2
    rw [integral_add hi (integrable_const _),integral_sub h4 hj,integral_const_mul,m4,m2,integral_const]
    norm_num
  have hM : MemLp widthSqScore 2 (gaussianReal 0 1) := by
    apply (memLp_two_iff_integrable_sq (by unfold widthSqScore; fun_prop)).2
    exact Integrable.of_integral_ne_zero (by rw [hs]; norm_num)
  refine ⟨hM,hmean,?_⟩
  rw [variance_eq_sub hM,hmean]
  simpa only [Pi.pow_apply,zero_pow (by decide : (2:ℕ)≠0),sub_zero] using hs

/-- The same coefficient is the log-likelihood score in the squared
half-width direction, not just a density derivative. -/
theorem reported_squared_width_log_coefficient {s : ℝ} (hs : 0<s) (m x : ℝ) :
    Tendsto (fun a : ℝ ↦ (fitLog x (a,m,s)-fitLog x (0,m,s))/a^2)
      (𝓝[>] 0) (𝓝 ((((x-m)/s)^2-1)/(6*s^2))) := by
  let Δ (a : ℝ) := fitDensity x (a,m,s)/fitDensity x (0,m,s)-1
  have h := reported_squared_width_density_coefficient hs m x
  change Tendsto (fun a ↦ Δ a/a^2) _ _ at h
  have ha : Tendsto (fun a : ℝ ↦ a^2) (𝓝[>] 0) (𝓝 0) := by
    have H : Tendsto (fun a : ℝ ↦ a^2) (𝓝 0) (𝓝 ((0:ℝ)^2)) := tendsto_id.pow 2
    simpa using H.mono_left (nhdsWithin_le_nhds : 𝓝[>] (0:ℝ)≤𝓝 0)
  have h0 := h.mul ha
  rw [mul_zero] at h0
  have hΔ : Tendsto Δ (𝓝[>] 0) (𝓝 0) := by
    apply h0.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with a ha
    exact div_mul_cancel₀ _ (pow_ne_zero _ (ne_of_gt ha))
  have hQ := ((Binet.logQuot_analytic (by norm_num : (-1:ℝ)<0)).continuousAt.tendsto).comp hΔ
  rw [Binet.logQuot_zero] at hQ
  have H := hQ.mul h
  rw [one_mul] at H
  apply H.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with a ha
  have hapos : 0<a := ha
  have hnum := fitDensity_pos (show (a,m,s)∈fitDomain from ⟨hapos.le,hs⟩) x
  have hden := fitDensity_pos (show ((0:ℝ),m,s)∈fitDomain from ⟨le_rfl,hs⟩) x
  have he : fitLog x (a,m,s)-fitLog x (0,m,s)=log (1+Δ a) := by
    unfold fitLog Δ
    rw [show 1+(fitDensity x (a,m,s)/fitDensity x (0,m,s)-1)=
         fitDensity x (a,m,s)/fitDensity x (0,m,s) by ring,
      log_div hnum.ne' hden.ne']
  rw [he]
  simp only [Function.comp_apply]
  by_cases hz : Δ a=0
  · simp [hz]
  · rw [Binet.logQuot_formula hz]
    field_simp [hz,ne_of_gt hapos]

/-- The actual standard-normal held-nuisance squared-width truth
score has its Gaussian limit. Estimator localization is distinct. -/
theorem widthSq_score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P (law (0,0,1))) :
    TendstoInDistribution (normalizedScore s widthSqScore)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((1/18:ℝ).toNNReal)) := by
  obtain ⟨h2,hm,hv⟩ := widthSq_moments
  have hg : Measurable widthSqScore := by unfold widthSqScore; fun_prop
  let X : ℕ→Ω→ℝ := fun i w ↦ widthSqScore (s.obs i w)
  have hmean : (∫ w,X 0 w ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvar : Var[X 0;P]=1/18 := by
    change Var[widthSqScore ∘ s.obs 0;P]=_
    rw [←variance_map hg.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq,hv]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 ((1/18:ℝ).toNNReal)) := ⟨measurable_id.aemeasurable,by simp [hvar]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ widthSqScore) (fun _ ↦ hg))
    (fun i ↦ (s.identDistrib i 0).comp hg)
  change TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt n)⁻¹*(∑ i∈Finset.range n,X i w-
    (n:ℝ)*(∫ w,X 0 w ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,smul_eq_mul]

#print axioms normal_ratio_integral
#print axioms normal_member
#print axioms kernel_deriv
#print axioms kernelD_deriv
#print axioms average_deriv
#print axioms average_normal_derivatives
#print axioms kernelDD_deriv
#print axioms kernelDDD_deriv
#print axioms averageD_deriv
#print axioms averageDD_deriv
#print axioms average_fourth_at_normal
#print axioms average_zero
#print axioms average_contDiff_two
#print axioms squared_width_coefficient
#print axioms reported_squared_width_density_coefficient
#print axioms standard_normal_law
#print axioms widthSq_moments
#print axioms reported_squared_width_log_coefficient
#print axioms widthSq_score_clt

end Asymptotics.BhattNormalContrast
end
