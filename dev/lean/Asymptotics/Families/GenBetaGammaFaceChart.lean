module

public import Asymptotics.Families.GenBetaSingularRidge
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

public section

open Real Set Filter Topology
namespace Asymptotics.GenBetaGammaFaceChart

/-- The linear term of the gamma-face log kernel is absorbed into the
effective rate. The remaining exact correction is an even hyperbolic
sinc term. -/
@[expose] noncomputable def correction (t : ℝ) : ℝ :=
  if t=0 then 0 else log (sinh (t/2)/(t/2))

theorem correction_even (t : ℝ) : correction (-t) = correction t := by
  by_cases ht : t=0
  · subst t
    norm_num [correction]
  · simp only [correction,ht,neg_eq_zero,ite_false,neg_div,sinh_neg]
    simp [div_neg]

theorem log_kernel_identity {a y : ℝ} (ha : 0 < a) (hy : 0 < y) :
    log (1-exp (-a*y)) =
      log a+log y-a*y/2+correction (a*y) := by
  have hz : 0 < a*y := mul_pos ha hy
  have h2 : 0 < a*y/2 := by positivity
  have hs : 0 < sinh (a*y/2) := sinh_pos_iff.mpr h2
  have he : 1-exp (-a*y)=a*y*exp (-(a*y)/2)*(sinh (a*y/2)/(a*y/2)) := by
    rw [sinh_eq]
    have hh : exp (-(a*y)/2)*exp (a*y/2)=1 := by
      rw [← exp_add,show -(a*y)/2+a*y/2=0 by ring,exp_zero]
    have hk : exp (-(a*y)/2)*exp (-(a*y/2))=exp (-a*y) := by
      rw [← exp_add]
      congr 1
      ring
    rw [show a*y*exp (-(a*y)/2)*((exp (a*y/2)-exp (-(a*y/2)))/2/(a*y/2)) =
      exp (-(a*y)/2)*(exp (a*y/2)-exp (-(a*y/2))) by field_simp]
    rw [mul_sub,hh,hk]
  rw [he,log_mul (mul_ne_zero hz.ne' (exp_pos _).ne') (div_pos hs h2).ne',
    log_mul hz.ne' (exp_pos _).ne',log_mul ha.ne' hy.ne',log_exp,correction,ite_eq_right hz.ne']
  ring

theorem log_shape_factor {a y q r : ℝ} (ha : 0 < a) (hy : 0 < y) :
    -r*y+(q-1)*log (1-exp (-a*y)) =
      -(r+(q-1)*a/2)*y+(q-1)*(log a+log y)+(q-1)*correction (a*y) := by
  rw [log_kernel_identity ha hy]
  ring

/-- Exact unit-upper-shape cancellation, so at q=1 there is no
higher-order power direction at all. -/
theorem unit_shape_exact (a y r : ℝ) :
    -r*y+((1:ℝ)-1)*log (1-exp (-a*y)) = -r*y := by ring

end Asymptotics.GenBetaGammaFaceChart
end
