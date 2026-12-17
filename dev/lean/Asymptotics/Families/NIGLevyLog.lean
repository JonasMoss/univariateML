module

public import Asymptotics.Families.NIGLevyScoreInverse
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false

/-! # Integrability of the log density at a Lévy corner

A reciprocal moment controls the singularity at the threshold. Above
one, the log grows more slowly than the fourth root, so the product
with the density is bounded by a multiple of x to the power −5/4.

## Deviations

The argument concerns the true density at zero rate, expressed in
positive distances from the threshold.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIGFaces
open scoped ENNReal
namespace Asymptotics.NIGLevyLaw
open NIGContinuationIGLaw

private theorem tail_bound {h x : ℝ} (hh : 0 < h) (hx : 1 < x) :
    ‖igDensity h 0 x * log x‖ ≤ 4 * sqrt (h/(2*π)) * x^(-5/4 : ℝ) := by
  have hx' := zero_lt_one.trans hx
  have hl := log_nonneg hx.le
  rw [Real.norm_of_nonneg (mul_nonneg (density_nonneg h 0 x) hl)]
  simp only [igDensity,ite_eq_left hx',mul_zero,sqrt_zero,zero_mul,sub_zero,zero_sub]
  have hd : sqrt (h/(2*π*x^3)) = sqrt (h/(2*π)) / x^(3/2 : ℝ) := by
    rw [show h/(2*π*x^3) = h/(2*π)/(x^3) by ring,sqrt_div (by positivity)]
    rw [sqrt_eq_rpow (x := x^3), ← rpow_natCast_mul hx'.le]
    norm_num
  have he : exp (-(h/(2*x))) ≤ 1 := exp_le_one_iff.mpr (neg_nonpos.mpr (by positivity))
  rw [hd]
  calc
    _ ≤ sqrt (h/(2*π)) / x^(3/2 : ℝ) * 1 * (x^(1/4 : ℝ) / (1/4)) := by
      gcongr
      exact log_le_rpow_div hx'.le (by norm_num)
    _ = _ := by
      rw [show (-5/4 : ℝ) = 1/4 - 3/2 by norm_num,rpow_sub hx']
      ring

theorem log_distance_integrable {h : ℝ} (hh : 0 < h) :
    Integrable log (law h 0) := by
  rw [← integrableOn_univ,← Iic_union_Ioi (a := (1 : ℝ)),integrableOn_union]
  constructor
  · have hi := NIGLevyScore.inverse_integrable hh 1
    simp only [pow_one] at hi
    apply (hi.integrableOn (s := Iic 1)).mono' measurable_log.aestronglyMeasurable
    filter_upwards [ae_restrict_of_ae (positive_side h),ae_restrict_mem measurableSet_Iic]
      with x hx hu
    have h₂ := log_le_sub_one_of_pos (inv_pos.mpr hx)
    rw [log_inv] at h₂
    rw [Real.norm_eq_abs,abs_of_nonpos (log_nonpos hx.le hu)]
    linarith
  · have hm := (NIGDistinctEscape.igDensity_continuous hh le_rfl).measurable
    rw [IntegrableOn,law,restrict_withDensity measurableSet_Ioi,
      integrable_withDensity_iff_integrable_smul' hm.ennreal_ofReal
        (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (density_nonneg _ _ _),smul_eq_mul]
    refine ((integrableOn_Ioi_rpow_of_lt (by norm_num : (-5/4 : ℝ) < -1)
      zero_lt_one).const_mul (4 * sqrt (h/(2*π)))).mono'
      (hm.mul measurable_log).aestronglyMeasurable ?_
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx using tail_bound hh hx

theorem log_integrable {h : ℝ} (hh : 0 < h) :
    Integrable (fun x ↦ log (igDensity h 0 x)) (law h 0) := by
  let _ := probability hh
  have hi := ((integrable_const (log (h/(2*π))/2)).sub
    (((log_distance_integrable hh).const_mul 3).div_const 2)).sub
      ((NIGLevyScore.inverse_integrable hh 1).const_mul (h/2))
  apply hi.congr
  filter_upwards [positive_side h] with x hx
  unfold igDensity
  rw [ite_eq_left hx,log_mul (by positivity) (exp_pos _).ne',log_exp,log_sqrt (by positivity),
    log_div hh.ne' (show 2*π*x^3 ≠ 0 by positivity),log_mul (by positivity : 2*π ≠ 0)
      (pow_ne_zero _ hx.ne'),log_pow]
  simp only [Pi.sub_apply,pow_one,mul_zero,sqrt_zero,zero_mul]
  rw [log_div hh.ne' (by positivity)]
  ring

end Asymptotics.NIGLevyLaw
