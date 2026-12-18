module

public import Asymptotics.Families.GB2EdgePenalty
public import Asymptotics.Families.GB2LayerCommon
public import Asymptotics.Families.GB2GammaCompletion
import Mathlib.MeasureTheory.Group.LIntegral

set_option linter.style.header false

/-! # Exact normalization at a GB2 one-sided edge

The integral normalizer of the common penalty gives the physical GB2
density and extends to reflected log gamma and double Pareto on the two
open axes. The coordinate z is log excess minus the adjusted contact.

## Deviations

The bulk rate is positive. At least one of the widths must be positive.
The hard trial has a support restriction and is treated separately.
-/

@[expose] public section
open Real MeasureTheory
namespace Asymptotics.GB2Edge
noncomputable section

def kernel (r u k z : ℝ) := exp (-r*z - (1+r*k)*penalty u k z)

def correction (r u k : ℝ) := -log (r * ∫ z, kernel r u k z)

variable {r u k : ℝ}

private def offset (r u k : ℝ) :=
  if 0 < u then
    if 0 < k then GB2LayerCommon.oneSidedCorrection (r*u) (u/k) - r*u*log (1+u/k)
    else -log (Gamma (1+r*u))
  else -log (1+r*k)

private theorem finite_offset (hr : 0 < r) (hu : 0 < u) (hk : 0 < k) (z : ℝ) :
    log r + offset r u k - r*z - (1+r*k)*penalty u k z =
      GB2LogLaw.logDensity (-u*log (1+u/k)) (1/u) (u/k) (r*u) z := by
  rw [GB2LayerCommon.gb2_pareto_chart (by positivity) (by positivity) (by positivity)]
  simp only [offset,penalty,ite_eq_left hu,ite_eq_left hk,GB2LayerCommon.softplus]
  rw [show 1/u*(r*u) = r by field_simp,
    show 1/u * (-u*log (1+u/k) - z) = -z/u - log (1+u/k) by field_simp; ring,
    exp_sub,exp_log (by positivity : 0 < 1+u/k),
    show u/k + r*u = (1+r*k)*(u/k) by field_simp]
  ring

private theorem gamma_offset (hr : 0 < r) (hu : 0 < u) (z : ℝ) :
    log r + offset r u 0 - r*z - (1+r*0)*penalty u 0 z =
      GB2GammaCompletion.baseLog (-z) (1/u,r*u,u*log (r*u),0) := by
  have h := mul_pos hr hu
  simp only [offset,penalty,ite_eq_left hu,lt_self_iff_false,ite_false,
    GB2GammaCompletion.baseLog,GB2GammaCompletion.Y]
  rw [show 1/u * (-z-u*log (r*u)) = -z/u - log (r*u) by field_simp,
    exp_sub,exp_log h,add_comm 1 (r*u),Gamma_add_one h.ne',
    log_mul h.ne' (Gamma_pos_of_pos h).ne',log_mul hr.ne' hu.ne',one_div,log_inv]
  field_simp
  ring

private theorem kink_offset (hr : 0 < r) (hk : 0 < k) (z : ℝ) :
    log r + offset r 0 k - r*z - (1+r*k)*penalty 0 k z =
      GB2DoubleParetoEnvelope.limitLog (1/k) r 0 z := by
  simp only [offset,penalty,lt_self_iff_false,ite_false,GB2DoubleParetoEnvelope.limitLog,
    zero_sub,sub_zero]
  rw [show 1/k*r/(1/k+r) = r/(1+r*k) by field_simp,
    log_div hr.ne' (by positivity)]
  rcases le_total 0 z with h|h
  · rw [max_eq_right (neg_nonpos.mpr h),max_eq_left h]
    ring
  · rw [max_eq_left (neg_nonneg.mpr h),max_eq_right h]
    field_simp
    ring

private theorem unit_mass (hr : 0 < r) (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : 0 < u + k) :
    (∫⁻ z, ENNReal.ofReal (exp (log r + offset r u k - r*z - (1+r*k)*penalty u k z))) = 1 := by
  rcases hu.eq_or_lt with rfl|hu
  · have hk : 0 < k := by simpa using hw
    simp_rw [kink_offset hr hk]
    exact GB2DoubleParetoEnvelope.limit_normalized (by positivity) hr 0
  rcases hk.eq_or_lt with rfl|hk
  · simp_rw [gamma_offset hr hu]
    rw [lintegral_neg_eq_self (fun z ↦ ENNReal.ofReal
      (exp (GB2GammaCompletion.baseLog z (1/u,r*u,u*log (r*u),0))))]
    have hz : (1/u,r*u,u*log (r*u),0) ∈ GB2GammaCompletion.domain :=
      ⟨by positivity,by positivity,le_rfl⟩
    simpa only [GB2GammaCompletion.L,GammaRatioSeam.ratioExt_zero,
      GammaRatioSeam.kernelExt_zero,add_zero] using GB2GammaCompletion.normalized hz
  simp_rw [finite_offset hr hu hk]
  exact GB2LogLaw.density_normalized _ (by positivity) (by positivity) (by positivity)

private theorem offset_mass (hr : 0 < r) (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : 0 < u + k) :
    (∫ z, kernel r u k z) = exp (-(log r + offset r u k)) := by
  have hp : Continuous (penalty u k) := by
    unfold penalty
    by_cases h : 0 < u
    · by_cases h' : 0 < k
      · simp only [ite_eq_left h,ite_eq_left h']
        fun_prop (disch := intros; positivity)
      · simp only [ite_eq_left h,ite_eq_right h']
        fun_prop
    · simp only [ite_eq_right h]
      fun_prop
  have h : (∫ z, exp (log r + offset r u k - r*z - (1+r*k)*penalty u k z)) = 1 := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (exp_pos _).le)
      (by fun_prop),unit_mass hr hu hk hw,ENNReal.toReal_one]
  have he (z : ℝ) : exp (log r + offset r u k - r*z - (1+r*k)*penalty u k z) =
      exp (log r + offset r u k) * kernel r u k z := by
    unfold kernel
    rw [← exp_add]
    ring_nf
  simp_rw [he,integral_const_mul] at h
  rw [exp_neg]
  exact eq_inv_of_mul_eq_one_right h

theorem kernel_integrable (hr : 0 < r) (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : 0 < u + k) :
    Integrable (kernel r u k) volume :=
  Integrable.of_integral_ne_zero ((offset_mass hr hu hk hw).trans_ne (exp_ne_zero _))

private theorem correction_eq (hr : 0 < r) (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : 0 < u + k) :
    correction r u k = offset r u k := by
  rw [correction,offset_mass hr hu hk hw,log_mul hr.ne' (exp_ne_zero _),log_exp]
  ring

theorem kernel_mass (hr : 0 < r) (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : 0 < u + k) :
    (∫ z, kernel r u k z) = exp (-(log r + correction r u k)) := by
  rw [correction_eq hr hu hk hw,offset_mass hr hu hk hw]

theorem correction_finite (hr : 0 < r) (hu : 0 < u) (hk : 0 < k) :
    correction r u k = GB2LayerCommon.oneSidedCorrection (r*u) (u/k) - r*u*log (1+u/k) := by
  rw [correction_eq hr hu.le hk.le (add_pos hu hk),offset,ite_eq_left hu,ite_eq_left hk]

theorem correction_gamma (hr : 0 < r) (hu : 0 < u) :
    correction r u 0 = -log (Gamma (1+r*u)) := by
  rw [correction_eq hr hu.le le_rfl (by positivity),offset,ite_eq_left hu,
    ite_eq_right (lt_irrefl _)]

theorem correction_kink (hr : 0 < r) (hk : 0 < k) :
    correction r 0 k = -log (1+r*k) := by
  rw [correction_eq hr le_rfl hk.le (by positivity),offset,ite_eq_right (lt_irrefl _)]

theorem finite_eq (hr : 0 < r) (hu : 0 < u) (hk : 0 < k) (z : ℝ) :
    log r + correction r u k - r*z - (1+r*k)*penalty u k z =
      GB2LogLaw.logDensity (-u*log (1+u/k)) (1/u) (u/k) (r*u) z := by
  rw [correction_eq hr hu.le hk.le (add_pos hu hk),finite_offset hr hu hk]

theorem gamma_eq (hr : 0 < r) (hu : 0 < u) (z : ℝ) :
    log r + correction r u 0 - r*z - (1+r*0)*penalty u 0 z =
      GB2GammaCompletion.baseLog (-z) (1/u,r*u,u*log (r*u),0) := by
  rw [correction_eq hr hu.le le_rfl (by positivity),gamma_offset hr hu]

theorem kink_eq (hr : 0 < r) (hk : 0 < k) (z : ℝ) :
    log r + correction r 0 k - r*z - (1+r*k)*penalty 0 k z =
      GB2DoubleParetoEnvelope.limitLog (1/k) r 0 z := by
  rw [correction_eq hr le_rfl hk.le (by positivity),kink_offset hr hk]

end
end Asymptotics.GB2Edge
end
