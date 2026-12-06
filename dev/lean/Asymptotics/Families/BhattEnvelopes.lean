module

public import Asymptotics.Families.Bhatt
import Mathlib.MeasureTheory.Integral.IntervalIntegral.IntegrationByParts
public import Asymptotics.Confine.Basic
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory Real UnivariateML.SkewLSGaussian ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Bhatt

/-- The actual fit domain includes the normal seam at half-width zero. -/
@[expose] def fitDomain : Set Param := {p | 0 ≤ p.1 ∧ 0 < p.2.2}

@[expose] noncomputable def fitDensity (x : ℝ) (p : Param) : ℝ :=
  if p.1=0 then φ ((x-p.2.1)/p.2.2)/p.2.2 else density x p

@[expose] noncomputable def fitLog (x : ℝ) (p : Param) : ℝ := Real.log (fitDensity x p)

theorem fitDensity_eq {p : Param} (hp : p ∈ domain) (x : ℝ) :
    fitDensity x p = density x p := by simp [fitDensity,hp.1.ne']

theorem fitDensity_pos {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    0 < fitDensity x p := by
  rcases hp.1.eq_or_lt with h | h
  · have he : p.1=0 := h.symm
    simpa [fitDensity,he] using div_pos (phi_pos ((x-p.2.1)/p.2.2)) hp.2
  · rw [fitDensity_eq ⟨h,hp.2⟩]
    exact density_pos ⟨h,hp.2⟩ x

theorem phi_cont : Continuous φ := continuous_iff_continuousAt.mpr (fun x ↦ (phi_hasDerivAt x).continuousAt)

theorem interval_mass (u v : ℝ) : Φ v - Φ u = ∫ z in u..v, φ z := by
  rw [cdf_integral,cdf_integral,intervalIntegral.integral_Iic_sub_Iic
    phi_integrable.integrableOn phi_integrable.integrableOn]

theorem fitDensity_average {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    fitDensity x p = (∫ z in (-1:ℝ)..1, φ ((x-p.2.1+p.1*z)/p.2.2))/(2*p.2.2) := by
  have hs : 0 < p.2.2 := hp.2
  rcases hp.1.eq_or_lt with h | h
  · have he : p.1=0 := h.symm
    simp [fitDensity,he,intervalIntegral.integral_const,smul_eq_mul]
    ring
  · rw [fitDensity_eq ⟨h,hs⟩]
    unfold density
    rw [interval_mass]
    have he (z : ℝ) : (x-p.2.1+p.1*z)/p.2.2 = (p.1/p.2.2)*z+(x-p.2.1)/p.2.2 := by ring
    simp_rw [he]
    rw [intervalIntegral.integral_comp_mul_add φ (div_ne_zero h.ne' hs.ne')]
    simp only [smul_eq_mul]
    rw [show p.1/p.2.2*(-1)+(x-p.2.1)/p.2.2=(x-p.2.1-p.1)/p.2.2 by ring,
        show p.1/p.2.2*1+(x-p.2.1)/p.2.2=(x-p.2.1+p.1)/p.2.2 by ring]
    field_simp

theorem fitDensity_bound_local {p : Param} (hp : p ∈ fitDomain) (x M : ℝ)
    (hM : ∀ z ∈ Icc (-1:ℝ) 1, φ ((x-p.2.1+p.1*z)/p.2.2) ≤ M) :
    fitDensity x p ≤ M/p.2.2 := by
  rw [fitDensity_average hp]
  have hc : Continuous (fun z : ℝ ↦ φ ((x-p.2.1+p.1*z)/p.2.2)) :=
    phi_cont.comp (by fun_prop)
  have hb := intervalIntegral.integral_mono_on (μ:=volume) (show (-1:ℝ)≤1 by norm_num)
    (hc.intervalIntegrable _ _) (continuous_const.intervalIntegrable _ _) hM
  rw [intervalIntegral.integral_const,smul_eq_mul] at hb
  apply (div_le_iff₀ (show 0<2*p.2.2 by have h := hp.2; positivity)).mpr
  rw [show M/p.2.2*(2*p.2.2)=2*M by field_simp [hp.2.ne']]
  linarith

theorem gaussian_peak (z : ℝ) : φ z ≤ φ 0 := by
  simp only [phi_formula,zero_pow (by decide : (2:ℕ)≠0),zero_div,neg_zero,Real.exp_zero,mul_one]
  exact mul_le_of_le_one_right (by positivity) (Real.exp_le_one_iff.mpr (neg_nonpos.mpr (by positivity)))

theorem fitDensity_scale_bound {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    fitDensity x p ≤ φ 0/p.2.2 :=
  fitDensity_bound_local hp x (φ 0) (fun _ _ ↦ gaussian_peak _)

theorem fitDensity_width_bound {p : Param} (hp : p ∈ fitDomain) (ha : 0<p.1) (x : ℝ) :
    fitDensity x p ≤ 1/(2*p.1) := by
  rw [fitDensity_eq ⟨ha,hp.2⟩]
  exact density_width_bound ⟨ha,hp.2⟩ x

theorem fitDensity_eq_likelihood {n : ℕ} (x : Fin n → ℝ) (p : Param) :
    UnivariateML.SkewLSBhatt.likelihood x p.1 p.2.1 p.2.2 = ∏ i, fitDensity (x i) p := by
  unfold UnivariateML.SkewLSBhatt.likelihood fitDensity density
  rfl

/-- Strong pointwise Gaussian tail penalty, valid even when the
scale approaches zero and uniformly across the normal seam. -/
theorem fitDensity_tail_bound {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    fitDensity x p ≤ φ 0/p.2.2 *
      Real.exp (-((max (|x-p.2.1|-p.1) 0)/p.2.2)^2/2) := by
  let d := max (|x-p.2.1|-p.1) 0
  have hs : 0<p.2.2 := hp.2
  have ha : 0≤p.1 := hp.1
  have hM (z : ℝ) (hz : z ∈ Icc (-1:ℝ) 1) :
      φ ((x-p.2.1+p.1*z)/p.2.2) ≤ φ 0*Real.exp (-(d/p.2.2)^2/2) := by
    have hz' : |z|≤1 := abs_le.mpr hz
    have hmul : |p.1*z|≤p.1 := by
      rw [abs_mul,abs_of_nonneg ha]
      exact mul_le_of_le_one_right ha hz'
    have htri : |x-p.2.1| ≤ |x-p.2.1+p.1*z|+|p.1*z| := by
      simpa using abs_sub (x-p.2.1+p.1*z) (p.1*z)
    have hd : d ≤ |x-p.2.1+p.1*z| := max_le (by linarith) (abs_nonneg _)
    have hd' : 0≤d := le_max_right _ _
    have he : (d/p.2.2)^2 ≤ ((x-p.2.1+p.1*z)/p.2.2)^2 := by
      have h := pow_le_pow_left₀ (div_nonneg hd' hs.le) ((div_le_div_iff_of_pos_right hs).mpr hd) 2
      simpa [div_pow,sq_abs] using h
    rw [phi_formula,phi_formula 0]
    simp only [zero_pow (by decide : (2:ℕ)≠0),zero_div,neg_zero,Real.exp_zero,mul_one]
    exact mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr (by linarith)) (by positivity)
  have h := fitDensity_bound_local hp x _ hM
  exact h.trans_eq (by dsimp [d]; ring)

theorem fitLog_tail_bound {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    fitLog x p ≤ Real.log (φ 0)-Real.log p.2.2-
      ((max (|x-p.2.1|-p.1) 0)/p.2.2)^2/2 := by
  have h := Real.log_le_log (fitDensity_pos hp x) (fitDensity_tail_bound hp x)
  rw [Real.log_mul (div_ne_zero (phi_pos 0).ne' hp.2.ne') (Real.exp_pos _).ne',
    Real.log_div (phi_pos 0).ne' hp.2.ne',Real.log_exp] at h
  change Real.log (fitDensity x p) ≤ _
  linarith

/-- Linear tail bound useful before the scale has been confined away
from zero. Two separated observations give coercivity of the mean. -/
theorem fitLog_linear_bound {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    fitLog x p ≤ Real.log (φ 0)-Real.log p.2.2+1/2+
      p.1/p.2.2-|x-p.2.1|/p.2.2 := by
  let d := max (|x-p.2.1|-p.1) 0
  have h := fitLog_tail_bound hp x
  have hD : (|x-p.2.1|-p.1)/p.2.2 ≤ d/p.2.2 :=
    (div_le_div_iff_of_pos_right hp.2).mpr (le_max_left _ _)
  rw [sub_div] at hD
  change _ ≤ Real.log (φ 0)-Real.log p.2.2-(d/p.2.2)^2/2 at h
  nlinarith [sq_nonneg (d/p.2.2-1)]

/-- Uniform in the Gaussian scale up to a finite upper bound. This
handles location escape even when scale tends to zero. -/
theorem fitDensity_uniform_far {p : Param} (hp : p ∈ fitDomain)
    {x S d : ℝ} (hS : 0<S) (hs : p.2.2≤S)
    (hd : S≤d) (hx : d≤|x-p.2.1|-p.1) :
    fitDensity x p ≤ φ 0/S*Real.exp (-(d/S)^2/2) := by
  have h := fitLog_tail_bound hp x
  have hd' : 0<d := hS.trans_le hd
  let w := S/p.2.2
  have hw : 1≤w := (le_div_iff₀ hp.2).mpr (by simpa using hs)
  have hw' : 0<w := zero_lt_one.trans_le hw
  have hlog := Real.log_le_sub_one_of_pos hw'
  have hw2 : w-1≤(w^2-1)/2 := by nlinarith [sq_nonneg (w-1)]
  have hDS : 1≤d/S := (le_div_iff₀ hS).mpr (by simpa using hd)
  have hDS2 : 1≤(d/S)^2 := by nlinarith
  have hP : 0≤w^2-1 := by nlinarith
  have hM := mul_le_mul_of_nonneg_right hDS2 hP
  have hT : Real.log w ≤ ((d/S)^2)*(w^2-1)/2 := by linarith
  rw [show w = S/p.2.2 from rfl,Real.log_div hS.ne' hp.2.ne'] at hT
  have he : (d/S)^2*((S/p.2.2)^2-1) = (d/p.2.2)^2-(d/S)^2 := by field_simp <;> ring
  rw [he] at hT
  have hD : (d/p.2.2)^2 ≤ (max (|x-p.2.1|-p.1) 0/p.2.2)^2 :=
    pow_le_pow_left₀ (div_nonneg hd'.le hp.2.le)
      ((div_le_div_iff_of_pos_right hp.2).mpr (hx.trans (le_max_left _ _))) 2
  apply (Real.log_le_log_iff (fitDensity_pos hp x) (mul_pos (div_pos (phi_pos 0) hS) (Real.exp_pos _))).mp
  rw [Real.log_mul (div_ne_zero (phi_pos 0).ne' hS.ne') (Real.exp_pos _).ne',
    Real.log_div (phi_pos 0).ne' hS.ne',Real.log_exp]
  change Real.log (fitDensity x p) ≤ _
  change Real.log (fitDensity x p) ≤ _ at h
  linarith

theorem measurable_fitDensity (p : Param) : Measurable (fun x ↦ fitDensity x p) := by
  by_cases h : p.1=0
  · simp only [fitDensity,h,ite_true]
    exact (phi_cont.measurable.comp (by fun_prop)).div_const _
  · simp only [fitDensity,h,ite_false,density]
    have hc := UnivariateML.SkewLSGaussian.cdf_continuous
    fun_prop

theorem integral_affine_phi {s : ℝ} (hs : 0<s) (b : ℝ) :
    (∫ x : ℝ, φ ((x+b)/s))=s := by
  rw [integral_add_right_eq_self (fun x : ℝ ↦ φ (x/s)) b,
    Measure.integral_comp_div,abs_of_pos hs,smul_eq_mul,φ,
    integral_gaussianPDFReal_eq_one 0 (by norm_num),mul_one]

theorem density_lintegral {p : Param} (hp : p ∈ fitDomain) :
    (∫⁻ x : ℝ, ENNReal.ofReal (fitDensity x p))=1 := by
  have hs : 0<p.2.2 := hp.2
  let f (x z : ℝ) := φ ((x-p.2.1+p.1*z)/p.2.2)
  have hfi (x : ℝ) : IntegrableOn (f x) (Ioc (-1:ℝ) 1) :=
    (phi_cont.comp (by fun_prop)).integrableOn_Ioc
  have hf (x : ℝ) : ENNReal.ofReal (fitDensity x p) =
      ENNReal.ofReal (1/(2*p.2.2))*(∫⁻ z in Ioc (-1:ℝ) 1, ENNReal.ofReal (f x z)) := by
    rw [fitDensity_average hp,intervalIntegral.integral_of_le (by norm_num : (-1:ℝ)≤1),
      div_eq_inv_mul,ENNReal.ofReal_mul (by positivity)]
    rw [← ofReal_integral_eq_lintegral_ofReal (hfi x) (ae_of_all _ fun z ↦ (phi_pos _).le)]
    congr 1
    simp [one_div]
  have hm : Measurable (fun w : ℝ × ℝ ↦ ENNReal.ofReal (f w.1 w.2)) :=
    (phi_cont.measurable.comp (by fun_prop)).ennreal_ofReal
  simp_rw [hf]
  rw [lintegral_const_mul _ (Measurable.lintegral_prod_right hm),lintegral_lintegral_swap hm.aemeasurable]
  have hφ (z : ℝ) : (∫⁻ x : ℝ, ENNReal.ofReal (f x z)) = ENNReal.ofReal p.2.2 := by
    have he : (∫ x, f x z)=p.2.2 := by
      simp only [f,show ∀ x : ℝ, x-p.2.1+p.1*z=x+(-p.2.1+p.1*z) from fun x ↦ by ring]
      exact integral_affine_phi hs _
    have hi : Integrable (fun x ↦ f x z) := Integrable.of_integral_ne_zero (by rw [he]; exact hs.ne')
    rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦ (phi_pos _).le),he]
  simp_rw [hφ]
  rw [lintegral_const,Measure.restrict_apply MeasurableSet.univ,univ_inter,Real.volume_Ioc]
  rw [← ENNReal.ofReal_mul hs.le,← ENNReal.ofReal_mul (by positivity)]
  have he : 1/(2*p.2.2)*(p.2.2*(1-(-1)))=1 := by field_simp; ring
  rw [he,ENNReal.ofReal_one]

@[expose] noncomputable def law (p : Param) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (fitDensity x p))

theorem law_probability {p : Param} (hp : p ∈ fitDomain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,density_lintegral hp]

theorem fitDensity_lower {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    φ 0/p.2.2*Real.exp (-((|x-p.2.1|+p.1)/p.2.2)^2/2) ≤ fitDensity x p := by
  have hs : 0<p.2.2 := hp.2
  have ha : 0≤p.1 := hp.1
  let M := φ 0*Real.exp (-((|x-p.2.1|+p.1)/p.2.2)^2/2)
  have hM (z : ℝ) (hz : z ∈ Icc (-1:ℝ) 1) :
      M ≤ φ ((x-p.2.1+p.1*z)/p.2.2) := by
    have hmul : |p.1*z|≤p.1 := by
      rw [abs_mul,abs_of_nonneg ha]
      exact mul_le_of_le_one_right ha (abs_le.mpr hz)
    have htri := abs_add_le (x-p.2.1) (p.1*z)
    have h := pow_le_pow_left₀ (div_nonneg (abs_nonneg _) hs.le)
      ((div_le_div_iff_of_pos_right hs).mpr (show |x-p.2.1+p.1*z|≤|x-p.2.1|+p.1 by linarith)) 2
    rw [div_pow,sq_abs,← div_pow] at h
    unfold M
    rw [phi_formula 0,phi_formula]
    simp only [zero_pow (by decide : (2:ℕ)≠0),zero_div,neg_zero,Real.exp_zero,mul_one]
    exact mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr (by linarith)) (by positivity)
  rw [fitDensity_average hp]
  have hc : Continuous (fun z : ℝ ↦ φ ((x-p.2.1+p.1*z)/p.2.2)) :=
    phi_cont.comp (by fun_prop)
  have h := intervalIntegral.integral_mono_on (μ:=volume) (show (-1:ℝ)≤1 by norm_num)
    (continuous_const.intervalIntegrable _ _) (hc.intervalIntegrable _ _) hM
  rw [intervalIntegral.integral_const,smul_eq_mul] at h
  apply (le_div_iff₀ (show 0<2*p.2.2 by positivity)).mpr
  have he : φ 0/p.2.2*Real.exp (-((|x-p.2.1|+p.1)/p.2.2)^2/2)*(2*p.2.2) = 2*M := by
    dsimp [M]
    field_simp
    <;> ring
  rw [he]
  linarith

theorem fitLog_lower {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    Real.log (φ 0)-Real.log p.2.2-((|x-p.2.1|+p.1)/p.2.2)^2/2 ≤ fitLog x p := by
  have h := Real.log_le_log (mul_pos (div_pos (phi_pos 0) hp.2) (Real.exp_pos _))
    (fitDensity_lower hp x)
  rw [Real.log_mul (div_ne_zero (phi_pos 0).ne' hp.2.ne') (Real.exp_pos _).ne',
    Real.log_div (phi_pos 0).ne' hp.2.ne',Real.log_exp] at h
  change _ ≤ Real.log (fitDensity x p)
  linarith

/-- Fixed-parameter Gaussian envelope, sufficient for all polynomial
moments and the log integrability of every competitor. -/
theorem gaussian_envelope {p : Param} (hp : p ∈ fitDomain) (x : ℝ) :
    fitDensity x p ≤ (φ 0/p.2.2*Real.exp ((|p.2.1|+p.1)^2/(2*p.2.2^2)))*
      Real.exp (-((4*p.2.2^2)⁻¹)*x^2) := by
  have hs : 0<p.2.2 := hp.2
  have ha : 0≤p.1 := hp.1
  let B := |p.2.1|+p.1
  let d := max (|x-p.2.1|-p.1) 0
  have htriangle : |x|≤d+B := by
    have h := abs_sub x p.2.1
    have h' : |x|≤|x-p.2.1|+|p.2.1| := by
      simpa using abs_add_le (x-p.2.1) p.2.1
    dsimp [d,B]
    linarith [le_max_left (|x-p.2.1|-p.1) 0]
  have hd : 0≤d := le_max_right _ _
  have hB : 0≤B := by dsimp [B]; positivity
  have H := pow_le_pow_left₀ (abs_nonneg _) htriangle 2
  rw [sq_abs] at H
  have hquad : x^2≤2*d^2+2*B^2 := by nlinarith [sq_nonneg (d-B)]
  apply (fitDensity_tail_bound hp x).trans
  rw [mul_assoc,← Real.exp_add]
  apply mul_le_mul_of_nonneg_left _ (div_nonneg (phi_pos 0).le hs.le)
  apply Real.exp_le_exp.mpr
  change -(d/p.2.2)^2/2 ≤ B^2/(2*p.2.2^2)+ -(4*p.2.2^2)⁻¹*x^2
  rw [div_pow]
  field_simp [hs.ne']
  linarith

theorem power_integrable {p : Param} (hp : p ∈ fitDomain) (j : ℕ) :
    Integrable (fun x : ℝ ↦ |x|^j) (law p) := by
  let C := φ 0/p.2.2*Real.exp ((|p.2.1|+p.1)^2/(2*p.2.2^2))
  let b := (4*p.2.2^2)⁻¹
  have hb : 0<b := by have hs := hp.2; dsimp [b]; positivity
  have hi : Integrable (fun x : ℝ ↦ x^j*Real.exp (-b*x^2)) := by
    simpa [Real.rpow_natCast] using integrable_rpow_mul_exp_neg_mul_sq hb
      (show (-1:ℝ)<(j:ℝ) by linarith [Nat.cast_nonneg (α:=ℝ) j])
  rw [law,integrable_withDensity_iff_integrable_smul'
    (measurable_fitDensity p).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine (hi.norm.const_mul C).mono' ?_ ?_
  · exact ((measurable_fitDensity p).ennreal_ofReal.ennreal_toReal.smul (by fun_prop : Measurable (fun x : ℝ ↦ |x|^j))).aestronglyMeasurable
  · exact ae_of_all _ fun x ↦ by
      rw [ENNReal.toReal_ofReal (fitDensity_pos hp x).le,smul_eq_mul,
        Real.norm_of_nonneg (mul_nonneg (fitDensity_pos hp x).le (pow_nonneg (abs_nonneg _) _)),
        norm_mul,Real.norm_of_nonneg (Real.exp_pos _).le,Real.norm_eq_abs,abs_pow]
      have h := mul_le_mul_of_nonneg_right (gaussian_envelope hp x) (pow_nonneg (abs_nonneg x) j)
      change _ ≤ C*(|x|^j*Real.exp (-b*x^2))
      exact h.trans_eq (by ring)

theorem fitLog_integrable {p q : Param} (hp : p ∈ fitDomain) (hq : q ∈ fitDomain) :
    Integrable (fun x ↦ fitLog x q) (law p) := by
  let := law_probability hp
  have hs : 0<q.2.2 := hq.2
  have ha : 0≤q.1 := hq.1
  let C := |Real.log (φ 0)-Real.log q.2.2|+(|q.2.1|+q.1)^2/q.2.2^2
  let D := 1/q.2.2^2
  refine ((integrable_const C).add ((power_integrable hp 2).const_mul D)).mono'
    ((measurable_fitDensity q).log.aestronglyMeasurable) ?_
  exact ae_of_all _ fun x ↦ by
    have htriangle : |x-q.2.1|+q.1 ≤ |x|+(|q.2.1|+q.1) := by linarith [abs_sub x q.2.1]
    have hsq := pow_le_pow_left₀ (show 0≤|x-q.2.1|+q.1 by positivity) htriangle 2
    have hquad : (|x-q.2.1|+q.1)^2 ≤ 2*x^2+2*(|q.2.1|+q.1)^2 := by
      nlinarith [sq_nonneg (|x|-(|q.2.1|+q.1)),sq_abs x]
    have hdiv := div_le_div_of_nonneg_right hquad (sq_nonneg q.2.2)
    rw [add_div,mul_div_assoc,mul_div_assoc] at hdiv
    have hD : 1/q.2.2^2*x^2 = x^2/q.2.2^2 := by ring
    have hL := fitLog_lower hq x
    have hU := fitLog_tail_bound hq x
    rw [div_pow] at hL
    rw [Real.norm_eq_abs]
    simp only [Pi.add_apply,sq_abs]
    apply abs_le.mpr
    constructor <;> dsimp [C,D] <;> rw [hD] <;> linarith [le_abs_self (Real.log (φ 0)-Real.log q.2.2),
      neg_abs_le (Real.log (φ 0)-Real.log q.2.2),sq_nonneg (max (|x-q.2.1|-q.1) 0/q.2.2),
      div_nonneg (sq_nonneg (|q.2.1|+q.1)) (sq_nonneg q.2.2),
      div_nonneg (sq_nonneg x) (sq_nonneg q.2.2)]

end Asymptotics.Bhatt

end
