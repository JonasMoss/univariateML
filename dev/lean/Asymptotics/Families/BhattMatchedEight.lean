module

public import Asymptotics.Families.Supp3BhattVarianceChart
import all Asymptotics.Families.Supp3BhattVarianceChart
import Asymptotics.Families.BhattEighth
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # The eighth-order Bhattacharjee expansion at fixed total variance

Write the standardized half-width as `t = a / σ` using the Gaussian component
standard deviation. The total variance is one. The quartic term is the
efficient score. The sextic term is centred and the eighth-order term
has expectation minus half the efficient information.

## Deviations

The written argument uses the half-width relative to the total standard
deviation, equal to `width t` in this chart. This changes the higher
coefficients but preserves their Gaussian means. This is a one-observation
expansion, without any estimator or selection statement.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.BhattMatchedEight
open Bhatt (fitLog)
open Supp3BhattVarianceChart BhattNormalLogTaylor

noncomputable def sixth (x : ℝ) := (2*x^6 - 9*x^4 - 36*x^2 + 33)/5670
noncomputable def eighth (x : ℝ) := -(3*x^8 - 16*x^6 - 54*x^4 - 48*x^2 + 177)/113400

noncomputable def series (x t : ℝ) := t^4*score x + t^6*sixth x + t^8*eighth x

private noncomputable def kernelPoly (z t : ℝ) :=
  t^2*((z^2-1)/6) + t^4*(-(z^4+4*z^2-2)/180) +
    t^6*((z^6+6*z^4+3*z^2-1)/2835) +
    t^8*(-(3*z^8+24*z^6+36*z^4-8*z^2+2)/113400)

private noncomputable def logPoly (t : ℝ) := t^2/6-t^4/36+t^6/162-t^8/648

private noncomputable def tailPoly (x t : ℝ) :=
  -t^10*x^8/28350 - 4*t^10*x^6/42525 + t^10*x^4/42525 + t^10*x^2/42525 -
    t^12*x^8/56700 - 22*t^12*x^6/382725 - t^12*x^4/28350 -
    t^14*x^8/255150 - t^14*x^6/127575 - t^16*x^8/3061800

private theorem matched_algebra (x t : ℝ) :
    kernelPoly (x*sqrt (1+t^2/3)) t - x^2*t^2/6 + logPoly t =
      series x t + tailPoly x t := by
  let z := x*sqrt (1+t^2/3)
  have hz : z^2=x^2*(1+t^2/3) := by
    unfold z
    rw [mul_pow, sq_sqrt (by positivity)]
  change kernelPoly z t - _ + _ = _
  unfold kernelPoly logPoly series score sixth eighth tailPoly
  rw [show z^4=(z^2)^2 by ring, show z^6=(z^2)^3 by ring, show z^8=(z^2)^4 by ring, hz]
  ring

private theorem log_error {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) :
    |log (1+t^2/3)/2 - logPoly t| ≤ t^9 := by
  have h0 := ht.1
  have h2 : t^2 ≤ 1 := by nlinarith [ht.2]
  have hn : |-(t^2/3)|=t^2/3 := by rw [abs_neg, abs_of_nonneg (by positivity)]
  have h := Real.abs_log_sub_add_sum_range_le (x:=-(t^2/3)) (by rw [hn]; linarith) 4
  rw [hn, sub_neg_eq_add] at h
  norm_num [Finset.sum_range_succ] at h
  have hl : 0 < 1-t^2/3 := by linarith
  have hu : (t^2/3)^5/(1-t^2/3) ≤ 2*t^9 := by
    apply (div_le_iff₀ hl).2
    have h10 : t^10 ≤ t^9 := pow_le_pow_of_le_one h0 ht.2 (by decide)
    nlinarith only [h10, pow_nonneg h0 9,
      mul_le_mul_of_nonneg_right h2 (pow_nonneg h0 9)]
  unfold logPoly
  obtain ⟨h₁,h₂⟩ := abs_le.mp (h.trans hu)
  apply abs_le.mpr
  constructor <;> linarith only [h₁, h₂]

private theorem tail_error {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) (x : ℝ) :
    |tailPoly x t| ≤ (1+|x|)^9*t^9 := by
  have h0 := ht.1
  have hx : 1 ≤ 1+|x| := le_add_of_nonneg_right (abs_nonneg _)
  have h (i j : ℕ) (hi : 9 ≤ i) (hj : j ≤ 9) :
      t^i*x^j ≤ (1+|x|)^9*t^9 := by
    rw [mul_comm ((1+|x|)^9)]
    have htj := pow_le_pow_of_le_one h0 ht.2 hi
    apply le_trans (mul_le_mul_of_nonneg_left (le_abs_self (x^j)) (pow_nonneg h0 i))
    rw [abs_pow]
    have hm := pow_le_pow_left₀ (abs_nonneg x)
      (show |x| ≤ 1+|x| by linarith) j
    exact mul_le_mul htj (hm.trans (pow_le_pow_right₀ hx hj)) (by positivity) (by positivity)
  unfold tailPoly
  apply abs_le.mpr
  constructor
  · linarith only [h 10 8 (by decide) (by decide), h 10 6 (by decide) (by decide),
      h 12 8 (by decide) (by decide), h 12 6 (by decide) (by decide),
      h 12 4 (by decide) (by decide), h 14 8 (by decide) (by decide),
      h 14 6 (by decide) (by decide), h 16 8 (by decide) (by decide),
      show 0 ≤ t^10*x^4 by positivity, show 0 ≤ t^10*x^2 by positivity,
      show 0 ≤ (1+|x|)^9*t^9 by positivity]
  · linarith only [h 10 4 (by decide) (by decide), h 10 2 (by decide) (by decide),
      show 0 ≤ t^10*x^8 by positivity, show 0 ≤ t^10*x^6 by positivity,
      show 0 ≤ t^12*x^8 by positivity, show 0 ≤ t^12*x^6 by positivity,
      show 0 ≤ t^12*x^4 by positivity, show 0 ≤ t^14*x^8 by positivity,
      show 0 ≤ t^14*x^6 by positivity, show 0 ≤ t^16*x^8 by positivity,
      show 0 ≤ (1+|x|)^9*t^9 by positivity]

/-- The log density at fixed mean and total variance agrees with the explicit
eighth-order polynomial up to a uniform ninth-order error. -/
theorem pointwise {t : ℝ} (ht : t ∈ Icc (0 : ℝ) 1) (x : ℝ) :
    |fitLog x (width t,0,scale t) - fitLog x (0,0,1) - series x t| ≤
      100000000000*(1+|x|)^9*t^9 := by
  have h0 := ht.1
  have h (z : ℝ) : |H z t - kernelPoly z t| ≤ 100000000*(1+|z|)^9*t^9 :=
    BhattEighth.log_taylor_bound ht
  have hs : sqrt (1+t^2/3) ≤ 2 := by
    apply (Real.sqrt_le_iff).mpr
    constructor
    · norm_num
    · nlinarith [ht.2]
  let z := x*sqrt (1+t^2/3)
  have hz : 1+|z| ≤ 2*(1+|x|) := by
    unfold z
    rw [abs_mul, abs_of_nonneg (sqrt_nonneg _)]
    linarith only [mul_le_mul_of_nonneg_left hs (abs_nonneg x)]
  have hH := (h z).trans (mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hz 9)
      (by norm_num)) (pow_nonneg h0 9))
  have hL := (log_error ht).trans (le_mul_of_one_le_left (pow_nonneg h0 9)
    (one_le_pow₀ (n:=9) (show 1 ≤ 1+|x| by simp)))
  have hP := tail_error ht x
  rw [physical_contrast h0]
  have ha := matched_algebra x t
  change kernelPoly z t - _ + _ = _ at ha
  have he : H z t - x^2*t^2/6 + log (1+t^2/3)/2 - series x t =
      (H z t - kernelPoly z t) + (log (1+t^2/3)/2 - logPoly t) + tailPoly x t := by
    linarith only [ha]
  change |H z t - x^2*t^2/6 + log (1+t^2/3)/2 - series x t| ≤ _
  rw [he]
  refine (abs_add_le _ _).trans (le_trans (add_le_add
    ((abs_add_le _ _).trans (add_le_add hH hL)) hP) ?_)
  rw [mul_pow]
  linarith only [show 0 ≤ (1+|x|)^9*t^9 by positivity]

/-- The order-six drift vanishes and the order-eight drift is
minus half the information in the fourth-power coordinate. -/
theorem coefficient_means :
    (∫ x, sixth x ∂gaussianReal 0 1) = 0 ∧
    (∫ x, eighth x ∂gaussianReal 0 1) = -1/2700 := by
  obtain ⟨h2,h4,h6,h8⟩ := Face.StudentT.gaussian_even_moments
  have i2 := Face.StudentT.gaussian_power_integrable 2
  have i4 := Face.StudentT.gaussian_power_integrable 4
  have i6 := Face.StudentT.gaussian_power_integrable 6
  have i8 := Face.StudentT.gaussian_power_integrable 8
  constructor
  · have h64 := (i6.const_mul 2).sub (i4.const_mul 9)
    have h642 := h64.sub (i2.const_mul 36)
    have e1 := integral_add h642 (integrable_const 33)
    have e2 := integral_sub h64 (i2.const_mul 36)
    simp only [Pi.sub_apply] at e1 e2
    unfold sixth
    rw [integral_div,e1,e2,
      integral_sub (i6.const_mul 2) (i4.const_mul 9), integral_const_mul, integral_const_mul,
      integral_const_mul, h6,h4,h2,integral_const]
    norm_num
  · have h86 := (i8.const_mul 3).sub (i6.const_mul 16)
    have h864 := h86.sub (i4.const_mul 54)
    have h8642 := h864.sub (i2.const_mul 48)
    have e1 := integral_add h8642 (integrable_const 177)
    have e2 := integral_sub h864 (i2.const_mul 48)
    have e3 := integral_sub h86 (i4.const_mul 54)
    simp only [Pi.sub_apply] at e1 e2 e3
    unfold eighth
    rw [integral_div, integral_neg, e1, e2, e3,
      integral_sub (i8.const_mul 3) (i6.const_mul 16), integral_const_mul, integral_const_mul,
      integral_const_mul, integral_const_mul, h8,h6,h4,h2,integral_const]
    norm_num

end Asymptotics.BhattMatchedEight
