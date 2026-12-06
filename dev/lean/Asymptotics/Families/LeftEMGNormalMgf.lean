module
public import Asymptotics.Families.EMGRegular
public import Asymptotics.Families.LeftEMGNormalInformation
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGNormalMgf
open EMGRegular UnivariateML.SkewLSGaussian

noncomputable def par (m s a : ℝ) : Parameter := WithLp.toLp 2 ![m,s,a]

theorem par_mem {m s a : ℝ} (hs : 0<s) (ha : 0<a) : par m s a∈domain := ⟨hs,ha⟩

theorem log_tilt {m s a t : ℝ} (hs : 0<s) (ha : 0<a) (ht : t<a) (x : ℝ) :
    t*x+logDensity x (par m s a)=
      log (a/(a-t))+m*t+s^2*t^2/2+
      logDensity x (par (m+s^2*t) s (a-t)) := by
  rw [logDensity_formula (par_mem hs ha),logDensity_formula (par_mem hs (sub_pos.mpr ht))]
  change t*x+(log a+(a*s)^2/2-a*(x-m)+log (Φ ((x-m)/s-a*s)))=
    log (a/(a-t))+m*t+s^2*t^2/2+
      (log (a-t)+((a-t)*s)^2/2-(a-t)*(x-(m+s^2*t))+log (Φ ((x-(m+s^2*t))/s-(a-t)*s)))
  rw [log_div ha.ne' (sub_pos.mpr ht).ne',
    show (x-(m+s^2*t))/s-(a-t)*s=(x-m)/s-a*s by field_simp [hs.ne']; ring]
  ring

/-- The exact moment generating function of the original EMG density
follows by a density tilt, without assuming a convolution representation. -/
theorem mgf_exact {m s a t : ℝ} (hs : 0<s) (ha : 0<a) (ht : t<a) :
    (∫ x,exp (t*x)*density (par m s a) x)=
      exp (log (a/(a-t))+m*t+s^2*t^2/2) := by
  have he (x : ℝ) : exp (t*x)*density (par m s a) x =
    exp (log (a/(a-t))+m*t+s^2*t^2/2)*density (par (m+s^2*t) s (a-t)) x := by
    have h := congrArg exp (log_tilt (m:=m) hs ha ht x)
    rw [exp_add,exp_add,show exp (logDensity x (par m s a))=density (par m s a) x from exp_log (density_pos (par_mem hs ha) x),
      show exp (logDensity x (par (m+s^2*t) s (a-t)))=density (par (m+s^2*t) s (a-t)) x from exp_log (density_pos (par_mem hs (sub_pos.mpr ht)) x)] at h
    exact h
  simp_rw [he,integral_const_mul,density_normalized (par_mem hs (sub_pos.mpr ht)),mul_one]

noncomputable def matched (τ : ℝ) := par (-τ) (sqrt (1-τ^2)) τ⁻¹

theorem log_mgf_matched {τ t : ℝ} (hτ : 0<τ) (hτ1 : τ<1) (ht : τ*t<1) :
    log (∫ x,exp (t*x)*density (matched τ) x)=
      t^2/2-log (1-τ*t)-τ*t-(τ*t)^2/2 := by
  have hs : 0<1-τ^2 := by nlinarith [mul_pos hτ (sub_pos.mpr hτ1)]
  have ht' : t<τ⁻¹ := by rw [← one_div]; apply (lt_div_iff₀ hτ).mpr; simpa [one_div,mul_comm] using ht
  rw [matched,mgf_exact (sqrt_pos.mpr hs) (inv_pos.mpr hτ) ht',log_exp,sq_sqrt hs.le,
    show τ⁻¹/(τ⁻¹-t)=(1-τ*t)⁻¹ by field_simp [hτ.ne',(sub_pos.mpr ht).ne',(sub_pos.mpr ht').ne'],
    log_inv]
  ring

/-- Cubic log-MGF tangent in the exact mean-zero/variance-one chart.
It identifies the sign and constant of the first non-Gaussian cumulant. -/
theorem cubic_log_mgf (t : ℝ) :
    Tendsto (fun τ : ℝ ↦
      (log (∫ x,exp (t*x)*density (matched τ) x)-t^2/2)/τ^3)
      (𝓝[>] 0) (𝓝 (t^3/3)) := by
  have hτ0 : Tendsto (fun τ : ℝ ↦ τ) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have ht0 := hτ0.mul_const t
  have hE : ∀ᶠ τ : ℝ in 𝓝[>] 0, 0<τ ∧ τ<1 ∧ |τ*t|<1 := by
    filter_upwards [self_mem_nhdsWithin,hτ0.eventually (Iio_mem_nhds zero_lt_one),ht0.abs.eventually (Iio_mem_nhds (by norm_num : |0*t|<1))] with τ h1 h2 h3
    exact ⟨h1,h2,h3⟩
  have hB : Tendsto (fun τ : ℝ ↦ |τ| * |t|^4/(1-|τ*t|)) (𝓝[>] 0) (𝓝 0) := by
    have H := (hτ0.abs.mul_const (|t|^4)).div (ht0.abs.const_sub 1) (by norm_num)
    change Tendsto (fun τ : ℝ ↦ |τ| * |t|^4/(1-|τ*t|)) _ _ at H
    simpa using H
  rw [Metric.tendsto_nhds]
  intro ε hε
  filter_upwards [hE,hB.eventually (Iio_mem_nhds hε)] with τ hτ hB'
  have ht : τ*t<1 := (le_abs_self _).trans_lt hτ.2.2
  rw [Real.dist_eq,log_mgf_matched hτ.1 hτ.2.1 ht]
  have H := abs_log_sub_add_sum_range_le hτ.2.2 3
  norm_num [Finset.sum_range_succ] at H
  apply lt_of_le_of_lt _ hB'
  have he : (t^2/2-log (1-τ*t)-τ*t-(τ*t)^2/2-t^2/2)/τ^3-t^3/3 =
    -(τ*t+(τ*t)^2/2+(τ*t)^3/3+log (1-τ*t))/τ^3 := by
    field_simp [hτ.1.ne']
    ring
  rw [he,abs_div,abs_neg,abs_of_nonneg (pow_nonneg hτ.1.le 3)]
  apply (div_le_div_of_nonneg_right H (pow_nonneg hτ.1.le 3)).trans_eq
  rw [abs_mul, mul_pow,abs_of_pos hτ.1]
  field_simp [hτ.1.ne',sub_ne_zero.mpr (ne_of_gt hτ.2.2)]

#print axioms mgf_exact
#print axioms cubic_log_mgf
end Asymptotics.LeftEMGNormalMgf
