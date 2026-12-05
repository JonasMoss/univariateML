module
public import Asymptotics.Families.GedCuspL2
import all Asymptotics.Families.GedCuspL2
import all Asymptotics.Families.L2PathShell
public import Asymptotics.Families.L2NormalizedMean

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.GedSubunit

theorem location_score_joint_measurable (w v : ℝ) :
    Measurable (fun z : ℝ × ℝ ↦ locationScore (z.1,w,v) z.2) := by
  have hS : Measurable NonSmooth.absSlope := by
    unfold NonSmooth.absSlope
    exact Measurable.ite measurableSet_Ioi measurable_const
      (Measurable.ite measurableSet_Iio measurable_const measurable_const)
  change Measurable (fun z : ℝ × ℝ ↦ v/w*NonSmooth.absSlope (z.2-z.1)*(|z.2-z.1|/w)^(v-1))
  have hm : Measurable (fun z : ℝ × ℝ ↦ z.2-z.1) := measurable_snd.sub measurable_fst
  exact (measurable_const.mul (hS.comp hm)).mul (by fun_prop)

theorem location_unitPath {p : Parameter} (hp : p∈domain) (x s h : ℝ) (hh : h≠0) :
    (∫ u, locationScore (s+u*h,p.2.1,p.2.2) x ∂Chaining.unitPath) =
      (logDensity x (s+h,p.2.1,p.2.2)-logDensity x (s,p.2.1,p.2.2))/h := by
  unfold Chaining.unitPath
  rw [integral_Icc_eq_integral_Ioc,← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1)]
  have he := intervalIntegral.integral_comp_add_mul (f := fun u ↦ locationScore (u,p.2.1,p.2.2) x)
    (a := 0) (b := 1) hh s
  simp only [mul_zero,mul_one,add_zero,smul_eq_mul] at he
  simp_rw [mul_comm _ h]
  rw [he,location_increment_integral hp x s (s+h)]
  ring

theorem location_unitPath_residual {p : Parameter} (hp : p∈domain) {s h : ℝ} (hh : h≠0)
    (x : ℝ) :
    (∫ u, (locationScore (s+u*h,p.2.1,p.2.2) x-locationScore p x) ∂Chaining.unitPath) =
      (logDensity x (s+h,p.2.1,p.2.2)-logDensity x (s,p.2.1,p.2.2))/h-locationScore p x := by
  have hi : Integrable (fun u ↦ locationScore (s+u*h,p.2.1,p.2.2) x) Chaining.unitPath := by
    unfold Chaining.unitPath
    change IntegrableOn (fun u ↦ locationScore (s+u*h,p.2.1,p.2.2) x) (Icc (0:ℝ) 1) volume
    rw [← intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num : (0:ℝ)≤1) (by finiteness)]
    -- use the direct affine substitution for integrability
    have h' := (location_score_intervalIntegrable hp x s (s+h)).comp_add_left s
    simp only [sub_self,add_sub_cancel_left] at h'
    have h'' := h'.comp_mul_left (c := h) (by finiteness) (by finiteness)
    simpa [mul_comm,div_self hh] using h''
  rw [integral_sub hi (integrable_const _),location_unitPath hp x s h hh,integral_const]
  simp

theorem location_normalizedL2 {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    Tendsto (fun h : ℝ ↦ ∫ x,((logDensity x (p.1+h,p.2.1,p.2.2)-logDensity x p)/h-
      locationScore p x)^2 ∂law p) (𝓝[≠] 0) (𝓝 0) := by
  let := law_isProbabilityMeasure hp
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  have hl := location_score_L2_continuous hp hv hv1
  obtain ⟨δ,hδ,hsmall⟩ := Metric.mem_nhds_iff.mp (hl.eventually (Iio_mem_nhds (half_pos hε)))
  have hnear : ∀ᶠ h : ℝ in 𝓝[≠] 0, |h|<δ :=
    nhdsWithin_le_nhds (by
      have he : {x : ℝ | |x|<δ}=Metric.ball 0 δ := by ext x; simp [Metric.mem_ball]
      rw [show {x : ℝ | |x|<δ}=Metric.ball 0 δ from he]
      exact Metric.ball_mem_nhds 0 hδ)
  have hnz : ∀ᶠ h : ℝ in 𝓝[≠] 0, h≠0 := self_mem_nhdsWithin
  filter_upwards [hnear,hnz] with h hh h0
  let g (u : ℝ) (x : ℝ) := locationScore (p.1+u*h,p.2.1,p.2.2) x-locationScore p x
  have hg : Measurable (Function.uncurry g) :=
    ((location_score_joint_measurable p.2.1 p.2.2).comp (by
      show Measurable (fun z : ℝ × ℝ ↦ (p.1+z.1*h,z.2));fun_prop)).sub
      ((location_score_measurable p).comp measurable_snd)
  have hLp (u : ℝ) : MemLp (g u) 2 (law p) :=
    ((score_shift_bounds hp hv hv1 (p.1+u*h)).1).sub (location_score_memLp hp hv)
  have hbound (u : ℝ) (hu : u∈Icc (0:ℝ) 1) : (∫ x,g u x^2 ∂law p)≤ε/2 := by
    apply le_of_lt
    apply hsmall
    rw [Metric.mem_ball,Real.dist_eq,add_sub_cancel_left,abs_mul,abs_of_nonneg hu.1]
    exact (mul_le_of_le_one_left (abs_nonneg h) hu.2).trans_lt hh
  have hAE : ∀ᵐ u ∂Chaining.unitPath, u∈Icc (0:ℝ) 1 := by
    unfold Chaining.unitPath
    exact ae_restrict_mem measurableSet_Icc
  have hI := Chaining.path_integral_sq_le (μ := Chaining.unitPath) g hg (C := ε/2)
    (by positivity) (ae_of_all _ hLp) (hAE.mono hbound)
  have he (x : ℝ) : (∫ u,g u x ∂Chaining.unitPath) =
      (logDensity x (p.1+h,p.2.1,p.2.2)-logDensity x p)/h-locationScore p x :=
    location_unitPath_residual hp h0 x
  have h' := hI.2
  simp_rw [he] at h'
  rw [Real.dist_eq,sub_zero,abs_of_nonneg (integral_nonneg fun x ↦ sq_nonneg _)]
  exact h'.trans_lt (by linarith)

theorem location_ratio_normalized {p : Parameter} (hp : p∈domain) (t : ℝ) :
    (∫ x,exp (logDensity x (t,p.2.1,p.2.2)-logDensity x p) ∂law p)=1 := by
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = exp (logDensity x p) :=
    ENNReal.toReal_ofReal (exp_pos _).le
  simp only [he,smul_eq_mul,← exp_add,add_sub_cancel]
  exact integral_density (show (t,p.2.1,p.2.2)∈domain from hp)

theorem location_mean_quadratic {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1) :
    Tendsto (fun h : ℝ ↦ (∫ x,logDensity x (p.1+h,p.2.1,p.2.2)-logDensity x p ∂law p)/h^2)
      (𝓝[≠] 0) (𝓝 (-locationInformation p/2)) := by
  let := law_isProbabilityMeasure hp
  let Δ (h x : ℝ) := logDensity x (p.1+h,p.2.1,p.2.2)-logDensity x p
  have hF : ∀ᶠ h : ℝ in 𝓝[≠] 0, MemLp (fun x ↦ Δ h x/h) 2 (law p) := by
    apply Eventually.of_forall
    intro h
    apply MemLp.of_bound (((measurable_logDensity (p.1+h,p.2.1,p.2.2)).sub (measurable_logDensity p)).div_const h).aestronglyMeasurable
      ((|h|/p.2.1)^p.2.2/|h|)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs,abs_div]
      apply div_le_div_of_nonneg_right
      · have h := contrast_abs_bound hp hv1 (p.1+h) x
        rwa [add_sub_cancel_left] at h
      · exact abs_nonneg _
  have hsmall (ε : ℝ) (hε : 0<ε) :
      ∀ᶠ h : ℝ in 𝓝[≠] 0, ∀ x, |Δ h x|<ε := by
    have hc : Tendsto (fun h : ℝ ↦ (|h|/p.2.1)^p.2.2) (𝓝 0) (𝓝 0) := by
      have h := (continuous_rpow_const hp.2.le).continuousAt.tendsto.comp
        ((continuous_abs.div_const p.2.1).continuousAt (x := (0:ℝ))).tendsto
      simpa [Function.comp_def,zero_rpow hp.2.ne'] using h
    filter_upwards [nhdsWithin_le_nhds (hc.eventually (Iio_mem_nhds hε))] with h hh x
    have h := contrast_abs_bound hp hv1 (p.1+h) x
    rw [add_sub_cancel_left] at h
    exact h.trans_lt hh
  have h := Chaining.normalized_scalar_mean Δ (locationScore p) (location_score_memLp hp hv)
    hF (location_normalizedL2 hp hv hv1) hsmall (Eventually.of_forall fun h ↦ location_ratio_normalized hp _)
  rwa [location_information hp hv] at h

end Asymptotics.GedSubunit
end
