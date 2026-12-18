module

public import Asymptotics.Families.GB2NormalChart
public import Mathlib.Probability.Distributions.Gaussian.Real
import Mathlib.MeasureTheory.Group.LIntegral

set_option linter.style.header false

/-! # Unit mass throughout the GB2 normal chart

At zero height the chart covers the log-gamma density in both orientations
and the Gaussian density at zero skew. At positive height it gives the
ordinary log-GB2 density.

## Deviations

None. Integration uses Lebesgue measure on the log observation scale.
-/

@[expose] public section
open Real MeasureTheory ProbabilityTheory

namespace Asymptotics.GB2Normal
noncomputable section

variable {M S x h : ℝ}

theorem gaussian_eq (M y : ℝ) (hS : 0 < S) :
    exp (logDensity M S 0 0 y) = gaussianPDFReal M (Real.toNNReal (S^2)) y := by
  have hπ : 0 < 2 * π := by positivity
  simp only [logDensity,standardLog,lt_self_iff_false,ite_false,ite_true,
    gaussianPDFReal_def,Real.coe_toNNReal _ (sq_nonneg S)]
  rw [show -log (2*π)/2 - ((y-M)/S)^2/2 - log S =
      -log (√(2*π)*S) + -(y-M)^2/(2*S^2) by
    rw [log_mul (sqrt_pos.mpr hπ).ne' hS.ne',log_sqrt hπ.le]
    field_simp
    ring,
    exp_add,exp_neg,exp_log (mul_pos (sqrt_pos.mpr hπ) hS),
    sqrt_mul hπ.le,sqrt_sq hS.le]

theorem zero_law :
    gaussianReal 0 1 =
      volume.withDensity (fun y ↦ ENNReal.ofReal (exp (logDensity 0 1 0 0 y))) := by
  rw [gaussianReal_of_var_ne_zero 0 (by norm_num)]
  simp_rw [gaussian_eq _ _ zero_lt_one,one_pow,Real.toNNReal_one]
  rfl

private theorem gamma_normalized (M : ℝ) (hS : 0 < S) (hx : x ≠ 0) :
    (∫⁻ y, ENNReal.ofReal (exp (GB2GammaCompletion.baseLog y
      (2*|x|/S,gammaShape x,M,0)))) = 1 := by
  have hz : (2*|x|/S,gammaShape x,M,0) ∈ GB2GammaCompletion.domain :=
    ⟨div_pos (by positivity) hS,by unfold gammaShape; positivity,le_rfl⟩
  have H := GB2GammaCompletion.normalized hz
  simpa only [GB2GammaCompletion.L,GammaRatioSeam.ratioExt_zero,
    GammaRatioSeam.kernelExt_zero,add_zero] using H

/-- Every positive-scale trial at nonnegative height is a probability density. -/
theorem normalized (hS : 0 < S) (hh : 0 ≤ h) :
    (∫⁻ y, ENNReal.ofReal (exp (logDensity M S x h y))) = 1 := by
  rcases hh.eq_or_lt with rfl|hh
  · rcases lt_trichotomy x 0 with hx|rfl|hx
    · simp_rw [gamma_eq M _ hS hx.ne (e := 1) (by rw [mul_one,abs_of_neg hx]),one_mul]
      exact gamma_normalized M hS hx.ne
    · simp_rw [gaussian_eq M _ hS]
      exact lintegral_gaussianPDFReal_eq_one _ (by simpa using (sq_pos_of_pos hS).ne')
    · simp_rw [gamma_eq M _ hS hx.ne' (e := -1) (by rw [abs_of_pos hx,mul_neg_one]),neg_one_mul]
      rw [lintegral_neg_eq_self (fun y ↦ ENNReal.ofReal (exp
        (GB2GammaCompletion.baseLog y (2*|x|/S,gammaShape x,-M,0))))]
      exact gamma_normalized (-M) hS hx.ne'
  simp_rw [finite_eq M x _ hS hh]
  have hp := physical_mem M x hS hh
  exact GB2LogLaw.density_normalized _ hp.1 hp.2.1 hp.2.2.1

end
end Asymptotics.GB2Normal
end
