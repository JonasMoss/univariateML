module
public import Asymptotics.Families.Twopiece2NormalSeam
import all Asymptotics.Face.StudentTUnconditional
import all UnivariateML.Family.StudentSkew

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece3StudentMills
open SkewStudentNormalCDF

theorem kernel_integrable {s : ℝ} (hs : s∈Icc (0:ℝ) 1) :
    Integrable (kernelExt s) volume := by
  rcases hs.1.eq_or_lt with h|h
  · rw [← h]
    rw [show kernelExt 0=UnivariateML.SkewLSGaussian.φ from funext kernel_zero]
    exact UnivariateML.SkewLSGaussian.phi_integrable
  · rw [show kernelExt s=UnivariateML.TDist.density 0 s⁻¹ 1 from funext (kernelExt_eq h hs.2)]
    exact UnivariateML.StudentSkew.student_integrable (inv_pos.mpr h)

theorem cdf_integral {s : ℝ} (hs : s∈Icc (0:ℝ) 1) (z : ℝ) :
    ordinaryCDFExt s z=∫ x in Iic z,kernelExt s x := by
  rcases hs.1.eq_or_lt with h|h
  · rw [← h,ordinaryCDFExt_zero]
    simp_rw [kernel_zero]
    exact UnivariateML.SkewLSGaussian.cdf_integral z
  · rw [ordinaryCDFExt_interior h hs.2]
    simp_rw [kernelExt_eq h hs.2]
    unfold UnivariateML.StudentSkew.studentCDF
    rw [SkewStudentCDF.density_mass (inv_pos.mpr h),div_one]

theorem log_kernel_formula {s : ℝ} (hs : 0<s) (x : ℝ) :
    log (kernelExt s x)=-(log (2*π)/2)+Binet.tRatioExt s-
      ((1+s)/(2*s))*log (1+s*x^2) := by
  unfold kernelExt
  rw [log_exp]
  by_cases hx : x=0
  · simp [hx]
  · rw [Binet.logQuot_formula (mul_ne_zero hs.ne' (pow_ne_zero _ hx))]
    field_simp [hs.ne',hx]
    <;> ring

theorem log_kernel_zero (x : ℝ) :
    log (kernelExt 0 x)=-(log (2*π)/2)-x^2/2 := by
  simp [kernelExt,Binet.tRatioExt_zero,Binet.logQuot_zero]

/-- A spatial move increasing the squared standardized observation
by at most D changes the density downwards by at most exp(-D).
The bound includes the Gaussian boundary. -/
theorem kernel_ratio_lower {s x y D : ℝ} (hs : s∈Icc (0:ℝ) 1)
    (hD : 0≤D) (hxy : y^2≤x^2+D) :
    kernelExt s x*exp (-D)≤kernelExt s y := by
  have hx : 0<kernelExt s x := exp_pos _
  have hy : 0<kernelExt s y := exp_pos _
  apply (log_le_log_iff (mul_pos hx (exp_pos _)) hy).mp
  rw [log_mul hx.ne' (exp_pos _).ne',log_exp]
  rcases hs.1.eq_or_lt with h|h
  · rw [← h,log_kernel_zero,log_kernel_zero]
    linarith
  · rw [log_kernel_formula h,log_kernel_formula h]
    have hnum : 0<1+s*x^2 := by positivity
    have hden : 0<1+s*y^2 := by positivity
    have he := log_le_sub_one_of_pos (div_pos hden hnum)
    rw [log_div hden.ne' hnum.ne'] at he
    have hratio : (1+s*y^2)/(1+s*x^2)-1≤s*D := by
      have h1 := mul_le_mul_of_nonneg_left hxy h.le
      have h2 : 0≤s*D := mul_nonneg h.le hD
      rw [sub_le_iff_le_add]
      apply (div_le_iff₀ hnum).2
      nlinarith only [h1,mul_nonneg h2 (mul_nonneg h.le (sq_nonneg x))]
    have hdiff : log (1+s*y^2)-log (1+s*x^2)≤s*D := he.trans hratio
    have hc : 0≤(1+s)/(2*s) := by positivity
    have hmul := mul_le_mul_of_nonneg_left hdiff hc
    have hmul' : ((1+s)/(2*s))*(s*D)≤D := by
      have h1 : (1+s)/2≤1 := by linarith [hs.2]
      have hh := mul_le_mul_of_nonneg_right h1 hD
      convert hh using 1 <;> field_simp [h.ne'] <;> ring
    nlinarith only [hmul,hmul']

/-- Uniform Mills bound for the whole nonnegative inverse-df interval.
This controls spatial and slant CDF scores, including the negative
selection tail, rather than only compact observation windows. -/
theorem mills_linear {s : ℝ} (hs : s∈Icc (0:ℝ) 1) (z : ℝ) :
    0<ordinaryCDFExt s z ∧
      kernelExt s z/ordinaryCDFExt s z≤exp 3*(1+|z|) := by
  let d := 1/(1+|z|)
  have hd : 0<d := by dsimp [d]; positivity
  have hd1 : d≤1 := (div_le_one (by positivity)).2 (by linarith [abs_nonneg z])
  have hdabs : d*|z|≤1 := by
    dsimp [d]
    rw [one_div,mul_comm,← div_eq_mul_inv]
    exact (div_le_one (by positivity)).2 (by linarith)
  have hsq (y : ℝ) (hy : y∈Ioo (z-d) z) : y^2≤z^2+3 := by
    have h1 : |y-z|≤d := abs_le.mpr ⟨by linarith [hy.1],by linarith [hy.2]⟩
    have h2 : |y|≤|z|+d := (by
      have h := abs_sub_le y z 0
      simpa only [sub_zero,add_comm] using h : |y|≤|z|+|y-z|).trans (by linarith)
    have h3 := pow_le_pow_left₀ (abs_nonneg y) h2 2
    rw [sq_abs] at h3
    have h4 : d^2≤1 := by
      have h := pow_le_pow_left₀ hd.le hd1 2
      simpa using h
    nlinarith only [h3,h4,hdabs,sq_abs z]
  have hInt := kernel_integrable hs
  have hlow : d*(kernelExt s z*exp (-3))≤ordinaryCDFExt s z := by
    rw [cdf_integral hs]
    have hmono : (∫ _y in Ioo (z-d) z,kernelExt s z*exp (-3))≤∫ y in Ioo (z-d) z,kernelExt s y := by
      apply integral_mono_ae (integrable_const _) hInt.integrableOn
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with y hy
      exact kernel_ratio_lower hs (by norm_num) (hsq y hy)
    have he : (∫ _y in Ioo (z-d) z,kernelExt s z*exp (-3))=d*(kernelExt s z*exp (-3)) := by
      simp only [integral_const,measureReal_def,Measure.restrict_apply_univ,Real.volume_Ioo,sub_sub_cancel,
        ENNReal.toReal_ofReal hd.le,smul_eq_mul]
    rw [he] at hmono
    exact hmono.trans (setIntegral_mono_set hInt.integrableOn
      (ae_of_all _ fun y ↦ (exp_pos _).le) (ae_of_all _ fun y hy ↦ hy.2.le))
  have hpos : 0<ordinaryCDFExt s z := (mul_pos hd (mul_pos (exp_pos _) (exp_pos _))).trans_le hlow
  refine ⟨hpos,?_⟩
  apply (div_le_iff₀ hpos).2
  have h := mul_le_mul_of_nonneg_left hlow (show 0≤exp 3*(1+|z|) by positivity)
  have he : exp 3*(1+|z|)*(d*(kernelExt s z*exp (-3)))=kernelExt s z := by
    dsimp [d]
    rw [exp_neg]
    field_simp [show 1+|z|≠0 by positivity,(exp_pos (3:ℝ)).ne']
    <;> ring
  rwa [he] at h

#print axioms mills_linear
end Asymptotics.Twopiece3StudentMills
