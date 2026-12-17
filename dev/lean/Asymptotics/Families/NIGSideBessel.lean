module

public import Asymptotics.Families.NIGBesselLocal
import all UnivariateML.Generic.NIGBessel
import Mathlib.Tactic

/-!
# A quadratic decay bound for the scaled Bessel log derivative

The second derivative kernel is dominated by the original kernel divided by
`(2*z)^2`. This makes two powers of the radius available for cancellation when
differentiating the skew-Cauchy score in the tilt direction.

## Deviations

None. The bound holds for every positive argument.
-/

set_option linter.style.header false

@[expose] public section

open Set Real MeasureTheory UnivariateML.NIGBessel
namespace Asymptotics.NIGDistinctEscape

theorem slopeSecond_scaled_bound {z : ℝ} (hz : 0 < z) :
    |slopeSecond z| ≤ scaled z / (2*z)^2 := by
  unfold slopeSecond scaled
  rw [← Real.norm_eq_abs, ← integral_div]
  apply norm_integral_le_of_norm_le ((scaled_int hz.le).div_const _)
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with u hu
  have hu' : 0 < u := hu
  let Q := √(u*(u+2*z))
  have hQ : 0 < Q := by dsimp [Q]; positivity
  have hQ2 : Q^2 = u*(u+2*z) := sq_sqrt (by positivity)
  rw [Real.norm_eq_abs, abs_neg, abs_of_nonneg (by positivity)]
  apply (div_le_div_iff₀ (pow_pos hQ 3) (by positivity)).2
  have h : u*(2*z) ≤ Q^2 := by rw [hQ2]; nlinarith
  calc
    _ = exp (-u)*(u*(2*z))^2 := by ring
    _ ≤ exp (-u)*(Q^2)^2 :=
      mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) h _) (exp_nonneg _)
    _ = exp (-u)*Q*Q^3 := by ring

theorem besselRatioDerivative_quadratic {z : ℝ} (hz : 0 < z) :
    |besselRatioDerivative z| ≤ 1/z^2 := by
  have hs : 0 < scaled z := zero_lt_one.trans_le (scaled_small_bounds hz.le).1
  unfold besselRatioDerivative
  calc
    _ ≤ |slopeSecond z/scaled z| + |(besselRatio z)^2| := abs_sub _ _
    _ ≤ scaled z / (2*z)^2 / scaled z + (1/(2*z))^2 := by
      rw [abs_div, abs_of_pos hs, abs_of_nonneg (sq_nonneg (besselRatio z))]
      exact add_le_add (div_le_div_of_nonneg_right (slopeSecond_scaled_bound hz) hs.le)
        (pow_le_pow_left₀ (besselRatio_bounds hz).1.le (besselRatio_bounds hz).2 2)
    _ ≤ 1/z^2 := by field_simp; norm_num

end Asymptotics.NIGDistinctEscape
