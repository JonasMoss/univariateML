module

public import UnivariateML.Generic.NIGBessel
public import Mathlib.Analysis.Complex.CauchyIntegral
public import Mathlib.Analysis.Complex.SqrtDeriv

import Mathlib.Tactic

set_option linter.style.header false

/-! Analyticity of the scaled Bessel integral on the positive real axis. -/

@[expose] public section

namespace UnivariateML.NIG3BesselAnalytic

open Set Filter MeasureTheory Real
open scoped Topology

noncomputable section

private def arg (z : ℂ) (u : ℝ) : ℂ := u*(u+2*z)
private def integrand (z : ℂ) (u : ℝ) : ℂ := (exp (-u):ℂ)*(arg z u).sqrt
private def derivIntegrand (z : ℂ) (u : ℝ) : ℂ := (exp (-u):ℂ)*((u:ℂ)/(arg z u).sqrt)

private theorem sqrt_sq_complex {z : ℂ} (hz : z ≠ 0) : z.sqrt^2 = z := by
  rw [sq, Complex.sqrt, ← Complex.cpow_add _ _ hz,
    show (2:ℂ)⁻¹ + 2⁻¹ = 1 by norm_num, Complex.cpow_one]

private theorem norm_sqrt_le {z : ℂ} {a : ℝ} (ha : 0 ≤ a) (h : ‖z‖ ≤ a^2) :
    ‖z.sqrt‖ ≤ a := by
  by_cases hz : z = 0
  · simpa [hz] using ha
  apply (sq_le_sq₀ (norm_nonneg _) ha).1
  rwa [← norm_pow, sqrt_sq_complex hz]

private theorem arg_re (z : ℂ) (u : ℝ) : (arg z u).re = u*(u+2*z.re) := by
  simp [arg, Complex.mul_re]

private theorem arg_slit {z : ℂ} {u : ℝ} (hz : 0 < z.re) (hu : 0 < u) :
    arg z u ∈ Complex.slitPlane :=
  Complex.mem_slitPlane_iff.mpr (Or.inl (by rw [arg_re]; positivity))

private theorem arg_ne_zero {z : ℂ} {u : ℝ} (hz : 0 < z.re) (hu : 0 < u) :
    arg z u ≠ 0 := fun h ↦ Complex.zero_notMem_slitPlane (h ▸ arg_slit hz hu)

private theorem integrand_deriv {z : ℂ} {u : ℝ} (hz : 0 < z.re) (hu : 0 < u) :
    HasDerivAt (fun z ↦ integrand z u) (derivIntegrand z u) z := by
  have h := ((hasDerivAt_id z).const_mul (2:ℂ)).const_add (u:ℂ)
  have ha : HasDerivAt (fun z ↦ arg z u) ((u:ℂ)*2) z := by
    simpa only [arg,id, mul_one] using h.const_mul (u:ℂ)
  have hh := ((Complex.hasDerivAt_sqrt (arg_slit hz hu)).comp z ha).const_mul (exp (-u):ℂ)
  convert hh using 1
  · rfl
  · unfold derivIntegrand Complex.sqrt
    rw [show (-1/2:ℂ) = -(2:ℂ)⁻¹ by ring, Complex.cpow_neg]
    ring

private theorem integrand_int {z : ℂ} (hz : 0 < z.re) :
    IntegrableOn (integrand z) (Ioi 0) := by
  have h0 : IntegrableOn (fun u : ℝ ↦ exp (-u)) (Ioi 0) := by
    simpa using GammaIntegral_convergent (show (0:ℝ) < 1 by norm_num)
  have h1 : IntegrableOn (fun u : ℝ ↦ exp (-u)*u) (Ioi 0) := by
    simpa only [show (2:ℝ)-1 = 1 by norm_num,rpow_one] using
      GammaIntegral_convergent (show (0:ℝ) < 2 by norm_num)
  have hb : IntegrableOn (fun u ↦ exp (-u)*(u+‖z‖)) (Ioi 0) := by
    convert h1.add (h0.mul_const ‖z‖) using 1
    funext u
    exact mul_add _ _ _
  apply hb.mono'
  · have hc : ContinuousOn (integrand z) (Ioi 0) := by
      apply ContinuousOn.mul (by fun_prop)
      exact Complex.continuousOn_sqrt.comp (by unfold arg; fun_prop)
        (fun _ hu ↦ arg_slit hz hu)
    exact (hc.aemeasurable measurableSet_Ioi).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
    have hu' : 0 < u := hu
    unfold integrand
    rw [norm_mul,Complex.norm_real,Real.norm_of_nonneg (exp_nonneg _)]
    apply mul_le_mul_of_nonneg_left _ (exp_nonneg _)
    apply norm_sqrt_le (by positivity)
    calc
      ‖arg z u‖ ≤ u*(u+2*‖z‖) := by
        unfold arg
        rw [norm_mul, Complex.norm_real, Real.norm_of_nonneg hu'.le]
        gcongr
        calc
          ‖(u:ℂ)+2*z‖ ≤ ‖(u:ℂ)‖+‖2*z‖ := norm_add_le _ _
          _ = u+2*‖z‖ := by
            rw [Complex.norm_real,Real.norm_of_nonneg hu'.le,norm_mul,Complex.norm_two]
      _ ≤ (u+‖z‖)^2 := by nlinarith only [sq_nonneg ‖z‖]

private theorem deriv_bound {z : ℂ} {u : ℝ} (hz : 0 < z.re) (hu : 0 < u) :
    ‖derivIntegrand z u‖ ≤ exp (-u) := by
  have hq : u ≤ ‖(arg z u).sqrt‖ := by
    apply (sq_le_sq₀ hu.le (norm_nonneg _)).1
    rw [← norm_pow, sqrt_sq_complex (arg_ne_zero hz hu)]
    exact (by rw [arg_re]; nlinarith only [mul_nonneg hu.le hz.le] :
      u^2 ≤ (arg z u).re).trans (Complex.re_le_norm _)
  have hqp : 0 < ‖(arg z u).sqrt‖ := hu.trans_le hq
  unfold derivIntegrand
  rw [norm_mul, Complex.norm_real, Real.norm_of_nonneg (exp_nonneg _),
    norm_div, Complex.norm_real, Real.norm_of_nonneg hu.le]
  simpa only [mul_one] using mul_le_mul_of_nonneg_left ((div_le_one hqp).2 hq) (exp_nonneg (-u))

private theorem scaled_complex_analytic :
    AnalyticOnNhd ℂ (fun z ↦ ∫ u in Ioi (0:ℝ), integrand z u) {z | 0 < z.re} := by
  have ho : IsOpen {z : ℂ | 0 < z.re} := isOpen_lt continuous_const Complex.continuous_re
  apply DifferentiableOn.analyticOnNhd _ ho
  intro z hz
  have h0 : IntegrableOn (fun u : ℝ ↦ exp (-u)) (Ioi 0) := by
    simpa using GammaIntegral_convergent (show (0:ℝ) < 1 by norm_num)
  have hcont : ContinuousOn (fun u : ℝ ↦ (arg z u).sqrt) (Ioi 0) :=
    Complex.continuousOn_sqrt.comp (by unfold arg; fun_prop) (fun _ hu ↦ arg_slit hz hu)
  have hdmeas : AEStronglyMeasurable (derivIntegrand z) (volume.restrict (Ioi 0)) := by
    apply ContinuousOn.aestronglyMeasurable _ measurableSet_Ioi
    unfold derivIntegrand
    apply ContinuousOn.mul (by fun_prop)
    exact (by fun_prop : ContinuousOn (fun u : ℝ ↦ (u:ℂ)) (Ioi 0 : Set ℝ)).div hcont
      (fun u hu hzero ↦ arg_ne_zero hz hu (by rw [← sqrt_sq_complex (arg_ne_zero hz hu),hzero,zero_pow (by decide)]))
  obtain ⟨_,hd⟩ := hasDerivAt_integral_of_dominated_loc_of_deriv_le (ho.mem_nhds hz)
    ((ho.eventually_mem hz).mono (fun _ hw ↦ (integrand_int hw).aestronglyMeasurable))
    (integrand_int hz) hdmeas
    ((ae_restrict_mem (μ := volume) measurableSet_Ioi).mono fun _ hu _ hw ↦ deriv_bound hw hu)
    h0 ((ae_restrict_mem (μ := volume) measurableSet_Ioi).mono fun _ hu _ hw ↦ integrand_deriv hw hu)
  exact hd.differentiableAt.differentiableWithinAt

/-- The scaled Bessel function used by the NIG density is real analytic
at every strictly positive argument. -/
theorem scaled_analyticAt {z : ℝ} (hz : 0 < z) : AnalyticAt ℝ NIGBessel.scaled z := by
  have h := (scaled_complex_analytic (z:ℂ) (by simpa using hz)).restrictScalars (𝕜 := ℝ)
  have ha := (Complex.reCLM.analyticAt _).comp (h.comp (Complex.ofRealCLM.analyticAt z))
  apply ha.congr
  filter_upwards [Ioi_mem_nhds hz] with w hw
  change (∫ u in Ioi (0:ℝ), integrand (w:ℂ) u).re = NIGBessel.scaled w
  unfold NIGBessel.scaled
  have hi := integrand_int (z := (w:ℂ)) (by simpa using hw)
  rw [show (∫ u in Ioi (0:ℝ), integrand (w:ℂ) u).re =
      ∫ u in Ioi (0:ℝ), (integrand (w:ℂ) u).re from (integral_re hi).symm]
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
  have hu' : 0 < u := hu
  have ht : arg (w:ℂ) u = ((u*(u+2*w):ℝ):ℂ) := by push_cast; rfl
  have hw' : 0 < w := hw
  unfold integrand
  rw [ht, Complex.sqrt_of_nonneg (by exact_mod_cast (show 0 ≤ u*(u+2*w) by positivity))]
  simp [Complex.exp_re]

end
end UnivariateML.NIG3BesselAnalytic
end
