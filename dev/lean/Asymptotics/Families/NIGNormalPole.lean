module

public import Asymptotics.Families.NIGContinuationNormalWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # A uniform upper bound for the log density near the normal pole

When the standardized observation has magnitude at least one, the
negative rationalized exponent absorbs both the logarithmic singularity
of the density and the first-order Bessel correction. For smaller
observations the denominator stays uniformly separated from zero.

## Deviations

The bound is one-sided and applies to strictly positive noise.
-/

@[expose] public section
open Real
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalSeam UnivariateML.NIGCollapse NIGContinuationNormalWindow

private theorem log_cost {d : ℝ} (hd : 0 < d) :
    -(3 * log d / 4) ≤ 3 + 3 / (8 * √d) := by
  have hl := log_le_sub_one_of_pos (show 0 < (4 * √d)⁻¹ by positivity)
  rw [log_inv,log_mul (by norm_num) (by positivity),log_sqrt hd.le] at hl
  have he : 3 / (8 * √d) = 3 / 2 * (4 * √d)⁻¹ := by ring
  rw [he]
  linarith only [hl,log_le_sub_one_of_pos (show (0:ℝ) < 4 by norm_num)]

theorem chart_upper {a b : ℝ} (ha : |a| ≤ 1 / 2) (hb : 0 < b) (hb' : b ≤ 1 / 3) (x : ℝ) :
    log (density (alpha a b) (beta a b) (delta a b) (y a b x)) ≤ -log (2*π)/2 + 4 := by
  have hd := D_pos (a := a) (x := x) hb
  have hp := denominator_pos (a := a) (x := x) hb
  have hs : 0 < √(D a b x) := sqrt_pos.mpr hd
  have hc : 3*b / (8 * √(D a b x)) ≤ 1 / (8 * √(D a b x)) :=
    div_le_div_of_nonneg_right (by linarith only [hb']) (by positivity)
  have he : 3 / (8 * √(D a b x)) + 1 / (8 * √(D a b x)) = 1 / (2 * √(D a b x)) := by
    field_simp
    ring
  apply (log_density_error hb).2.trans
  unfold smoothLog
  rcases le_total |x| 1 with hx | hx
  · have hax : |a*x| ≤ 1/2 := by
      rw [abs_mul]
      exact (mul_le_of_le_one_right (abs_nonneg _) hx).trans ha
    have hs' : 1/2 ≤ √(D a b x) := by
      apply (sq_le_sq₀ (by norm_num) hs.le).mp
      rw [sq_sqrt hd.le]
      linarith only [(denominator_window hb.le hax).1]
    have ht : 1 / (2 * √(D a b x)) ≤ 1 := by
      rw [div_le_iff₀ (by positivity)]
      linarith
    linarith only [log_cost hd,hc,he,ht,div_nonneg (sq_nonneg x) hp.le]
  have hx' : 1 ≤ x^2 := by simpa using pow_le_pow_left₀ zero_le_one hx 2
  have hden : √(D a b x) + 1 + a*x ≤ 2 * √(D a b x) := by
    have ht : |1+a*x| ≤ √(D a b x) := by
      apply (sq_le_sq₀ (abs_nonneg _) hs.le).mp
      rw [sq_abs,sq_sqrt hd.le]
      exact le_add_of_nonneg_right (mul_nonneg hb.le (sq_nonneg x))
    linarith only [ht,le_abs_self (1+a*x)]
  have ht := (div_le_div_of_nonneg_left zero_le_one hp hden).trans
    (div_le_div_of_nonneg_right hx' hp.le)
  linarith only [log_cost hd,hc,he,ht]

end Asymptotics.NIGNormalFit
