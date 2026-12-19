module

public import Asymptotics.Families.GenBetaRidgeStationary
import all Asymptotics.Families.GenBetaRidgeInformation
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Derivative variance of the stationary ridge score

Expand the squared kernel slope by a differentiated geometric series.
The integral of each term reduces to a Gamma moment. Integration by
parts on the log scale makes the unit kernel orthogonal to its derivative.

## Deviations

The result is an exact deterministic identity. It does not establish
sample path regularity of a Gaussian process.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
open UnivariateML.MC2TrigammaIntegral (summable_shifted_inv_pow)
noncomputable section

private def mode (j : ℕ) (x : ℝ) := j * (x^2 * exp (-((1+j) * x)))

private theorem mode_integral (j : ℕ) :
    (∫ x in Ioi (0 : ℝ), mode j x) = 2 * (1/(1+(j:ℝ))^2 - 1/(1+(j:ℝ))^3) := by
  have hg : Gamma 3 = 2 := by norm_num
  have h := integral_rpow_mul_exp_neg_mul_Ioi (show (0 : ℝ) < 3 by norm_num)
    (show 0 < 1+(j:ℝ) by positivity)
  rw [hg, show (3 : ℝ) - 1 = 2 by norm_num] at h
  simp only [Real.rpow_ofNat] at h
  unfold mode
  rw [integral_const_mul, h]
  field_simp
  ring

private theorem mode_integrable (j : ℕ) : IntegrableOn (mode j) (Ioi 0) := by
  by_cases hj : j = 0
  · subst j
    unfold mode
    simp
  by_contra h
  have ht := mode_integral j
  rw [integral_undef h] at ht
  have hp : (0 : ℝ) < j := by exact_mod_cast Nat.pos_of_ne_zero hj
  field_simp at ht
  linarith

private theorem mode_sum {x : ℝ} (hx : 0 < x) :
    (∑' j, mode j x) = (x / (exp x - 1))^2 := by
  have h : ‖exp (-x)‖ < 1 := by
    rw [Real.norm_eq_abs, abs_of_pos (exp_pos _)]
    exact exp_lt_one_iff.mpr (by linarith)
  have H := ((hasSum_coe_mul_geometric_of_norm_lt_one h).mul_left (x^2 * exp (-x))).tsum_eq
  have he (j : ℕ) : mode j x = x^2 * exp (-x) * (j * exp (-x)^j) := by
    rw [mode, show -((1+(j:ℝ))*x) = -x + j * (-x) by ring, exp_add, Real.exp_nat_mul]
    ring
  simp_rw [he]
  rw [H, Real.exp_neg]
  have hne : exp x ≠ 0 := (exp_pos _).ne'
  have hu : exp x - 1 ≠ 0 := ne_of_gt (sub_pos.mpr (Real.one_lt_exp_iff.mpr hx))
  rw [show 1 - (exp x)⁻¹ = (exp x - 1) / exp x by field_simp]
  field_simp

theorem kernel_slope_integral :
    (∫ x in Ioi (0 : ℝ), (x / (exp x - 1)) ^ 2) = 2 * deriv psi 1 - info := by
  have h₂ := summable_shifted_inv_pow one_pos (k := 2) (by decide)
  have h₃ := summable_shifted_inv_pow one_pos (k := 3) (by decide)
  have hs : Summable (fun j ↦ ∫ x in Ioi (0 : ℝ), ‖mode j x‖) := by
    have hn (j : ℕ) (x : ℝ) : ‖mode j x‖ = mode j x :=
      (Real.norm_eq_abs _).trans (abs_of_nonneg (by unfold mode; positivity))
    simp_rw [hn, mode_integral]
    exact (h₂.sub h₃).mul_left 2
  have he : (fun x ↦ (x / (exp x - 1)) ^ 2) =ᵐ[volume.restrict (Ioi 0)]
      fun x ↦ ∑' j, mode j x := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
    exact (mode_sum hx).symm
  rw [integral_congr_ae he, ← integral_tsum_of_summable_integral_norm mode_integrable hs]
  simp_rw [mode_integral]
  rw [tsum_mul_left, h₂.tsum_sub h₃, info, (psi_deriv_series one_pos).deriv,
    (psi_second_series one_pos).deriv]
  ring

private def slope (v : ℝ) := exp (v / 2) * (exp v / (exp (exp v) - 1)) / sqrt info

private theorem slope_integral :
    (∫ v, slope v ^ 2) = (2 * deriv psi 1 - info) / info := by
  have he (v : ℝ) : slope v ^ 2 =
      (exp v • (exp v / (exp (exp v) - 1))^2) / info := by
    rw [slope, div_pow, mul_pow, sq_sqrt info_pos.le, sq (exp _), ← exp_add, add_halves,
      smul_eq_mul]
  simp_rw [he]
  rw [integral_div, integral_comp_exp (fun x ↦ (x / (exp x - 1)) ^ 2), kernel_slope_integral]

private theorem slope_memLp : MemLp slope 2 volume := by
  have hp : 0 < 2 * deriv psi 1 - info := by
    have h₂ := summable_shifted_inv_pow one_pos (k := 2) (by decide)
    have h₃ := summable_shifted_inv_pow one_pos (k := 3) (by decide)
    rw [info, (psi_deriv_series one_pos).deriv, (psi_second_series one_pos).deriv,
      neg_mul, neg_neg, ← mul_sub, ← h₂.tsum_sub h₃]
    apply mul_pos (by norm_num)
    refine (h₂.sub h₃).tsum_pos ?_ 1 (by norm_num)
    intro j
    exact sub_nonneg.mpr (one_div_le_one_div_of_le (by positivity)
      (pow_le_pow_right₀ (by simp) (show 2 ≤ 3 by decide)))
  apply (memLp_two_iff_integrable_sq (by unfold slope; fun_prop)).mpr
  by_contra h
  exact (div_pos hp info_pos).ne' (slope_integral.symm.trans (integral_undef h))

private theorem kernel_derivative {x : ℝ} (hx : 0 < x) :
    HasDerivAt kernel (1 / (exp x - 1)) x := by
  have hz : 0 < 1 - exp (-x) := sub_pos.mpr (exp_lt_one_iff.mpr (by linarith))
  have h := (((hasDerivAt_id' x).neg.exp).const_sub 1).log hz.ne'
  convert h using 1
  · rfl
  · simp only [Pi.neg_apply, exp_neg]
    have ht := exp_pos x
    field_simp

private theorem stationary_D (v : ℝ) :
    HasDerivAt stationary (stationary v / 2 + slope v) v := by
  have h₁ := ((hasDerivAt_id' v).div_const 2).exp
  have h₂ := (kernel_derivative (exp_pos v)).comp v (Real.hasDerivAt_exp v)
  convert (h₁.mul h₂).div_const (sqrt info) using 1
  · rfl
  · simp only [stationary, slope, Function.comp_apply]
    ring

theorem stationary_deriv_memLp : MemLp (deriv stationary) 2 volume := by
  have he : deriv stationary = (fun v ↦ (2 : ℝ)⁻¹ * stationary v) + slope := by
    ext v
    rw [(stationary_D v).deriv, Pi.add_apply]
    ring
  rw [he]
  exact (stationary_memLp.const_mul _).add slope_memLp

theorem stationary_deriv_orthogonal :
    (∫ v, stationary v * deriv stationary v) = 0 := by
  have hd (v : ℝ) : HasDerivAt stationary (deriv stationary v) v :=
    (stationary_D v).differentiableAt.hasDerivAt
  have h := integral_mul_deriv_eq_deriv_mul_of_integrable (fun v _ ↦ hd v) (fun v _ ↦ hd v)
    (stationary_memLp.integrable_mul stationary_deriv_memLp)
    (stationary_deriv_memLp.integrable_mul stationary_memLp)
    (stationary_memLp.integrable_mul stationary_memLp)
  simp_rw [mul_comm (deriv stationary _)] at h
  linarith

theorem stationary_deriv_integral :
    (∫ v, deriv stationary v ^ 2) = 2 * deriv psi 1 / info - 5 / 4 := by
  have he (v : ℝ) : deriv stationary v ^ 2 =
      slope v ^ 2 + stationary v * deriv stationary v - stationary v ^ 2 / 4 := by
    rw [(stationary_D v).deriv]
    ring
  have hi : Integrable (fun v ↦ stationary v * deriv stationary v) :=
    stationary_memLp.integrable_mul stationary_deriv_memLp
  have hg := slope_memLp.integrable_sq
  have ha := hg.add hi
  simp only [Pi.add_def] at ha
  simp_rw [he]
  rw [integral_sub ha (stationary_memLp.integrable_sq.div_const 4), integral_add hg hi,
    slope_integral, stationary_deriv_orthogonal, integral_div, stationary_sq_integral]
  have h := info_pos
  field_simp
  ring

theorem stationary_differentiable : Differentiable ℝ stationary :=
  fun v ↦ (stationary_D v).differentiableAt

theorem stationary_deriv_continuous : Continuous (deriv stationary) := by
  have he : deriv stationary = fun v ↦ stationary v / 2 + slope v :=
    funext fun v ↦ (stationary_D v).deriv
  rw [he]
  refine (stationary_differentiable.continuous.div_const _).add ?_
  unfold slope
  have h (x : ℝ) : exp (exp x) - 1 ≠ 0 :=
    ne_of_gt (sub_pos.mpr (Real.one_lt_exp_iff.mpr (exp_pos _)))
  fun_prop (disch := exact h _)

theorem stationary_deriv_pos : 0 < 2 * deriv psi 1 / info - 5 / 4 := by
  rw [← stationary_deriv_integral]
  refine lt_of_le_of_ne (integral_nonneg fun _ ↦ sq_nonneg _) fun he ↦ ?_
  have h := (integral_eq_zero_iff_of_nonneg (fun _ ↦ sq_nonneg _)
    stationary_deriv_memLp.integrable_sq).mp he.symm
  have hd (x : ℝ) : deriv stationary x = 0 := by
    have hz := Measure.eq_of_ae_eq h (stationary_deriv_continuous.pow 2) continuous_const
    exact sq_eq_zero_iff.mp (congrFun hz x)
  have hc := is_const_of_deriv_eq_zero stationary_differentiable hd
  have h₁ : corr 1 = 1 := by
    refine Eq.trans ?_ stationary_sq_integral
    unfold corr
    exact integral_congr_ae (ae_of_all _ fun v ↦ by dsimp; rw [hc (v + 1) v, sq])
  have h₂ := corr_abs_lt_one (t := 1) one_ne_zero
  rw [h₁, abs_one] at h₂
  exact lt_irrefl _ h₂

#print axioms stationary_deriv_integral
#print axioms stationary_deriv_pos

end
end Asymptotics.GenBetaRidge
end
