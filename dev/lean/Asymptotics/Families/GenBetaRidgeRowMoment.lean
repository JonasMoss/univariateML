module

public import Asymptotics.Families.GenBetaRidgeRow
public import Asymptotics.Families.GenBetaRidgeScanMoment

set_option linter.style.header false

/-! # Moment estimates for one scan row

The second and fourth moments control the absolute third moment.
The inequality x |log (1 - exp (-x))| ≤ 1 also makes the bulk
covariance small at large powers.

## Deviations

These bounds apply to a single standardized exponential observation.
The third moment estimate uses powers of at least one.
-/

public section
open Real MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge

local notation "Q" => expMeasure 1
variable {a : ℝ}

theorem scoreOne_measurable (a : ℝ) : Measurable (scoreOne a) := by
  unfold scoreOne kernel
  fun_prop

theorem scoreOne_memLp_three (ha : 0 < a) : MemLp (scoreOne a) 3 Q := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  unfold scoreOne
  simp only [div_eq_mul_inv]
  exact (((kernel_memLp_four ha).mono_exponent (by norm_num)).const_mul _).mul_const _

theorem scoreOne_centered (ha : 0 < a) : (∫ y, scoreOne a y ∂Q) = 0 := by
  unfold scoreOne
  rw [integral_div, integral_const_mul, kernel_centered ha, mul_zero, zero_div]

private theorem cube_bound (x : ℝ) : |x| ^ 3 ≤ x ^ 2 + x ^ 4 := by
  have h := sq_nonneg (|x| ^ 2 - |x|)
  rw [← sq_abs x, ← Even.pow_abs (by decide : Even (4:ℕ))]
  linarith [pow_nonneg (abs_nonneg x) 3]

private theorem kernel_third :
    ∃ C > (0 : ℝ), ∀ a : ℝ, 1 ≤ a →
      (∫ y, |kernel (a * y) + center (1 / a)| ^ 3 ∂Q) ≤ C / a := by
  obtain ⟨K,hK,h⟩ := kernel_fourth
  have hi := info_pos
  refine ⟨3 * info + K, by positivity, ?_⟩
  intro a ha
  let f (y : ℝ) := kernel (a*y) + center (1/a)
  have hp := one_pos.trans_le ha
  have h2 : Integrable (fun y ↦ f y ^ 2) Q := by
    have h' : MemLp f (↑(2 : ℕ)) Q := by simpa [f] using kernel_memLp hp
    simpa only [Real.norm_eq_abs, sq_abs] using h'.integrable_norm_pow (by decide)
  have h4 : Integrable (fun y ↦ f y ^ 4) Q := by
    have h' : MemLp f (↑(4 : ℕ)) Q := by simpa [f] using kernel_memLp_four hp
    simpa only [Real.norm_eq_abs, Even.pow_abs (by decide : Even (4:ℕ))] using
      h'.integrable_norm_pow (by decide)
  refine (integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity)
    (h2.add h4) (ae_of_all _ fun y ↦ cube_bound (f y))).trans ?_
  simp only [Pi.add_apply]
  rw [integral_add h2 h4, add_div]
  exact add_le_add (kernel_second_le ha) (h a ha)

theorem scoreOne_third : ∃ C > (0 : ℝ), ∀ a : ℝ, 1 ≤ a →
    (∫ y, |scoreOne a y| ^ 3 ∂Q) ≤ C * sqrt a := by
  obtain ⟨K,hK,h⟩ := kernel_third
  have hi := info_pos
  refine ⟨K / (sqrt info)^3, by positivity, ?_⟩
  intro a ha
  have hp := one_pos.trans_le ha
  simp only [scoreOne, abs_div, abs_mul, abs_of_nonneg (sqrt_nonneg _), div_pow, mul_pow,
    integral_div, integral_const_mul]
  refine (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_left (h a ha)
    (by positivity)) (by positivity)).trans_eq ?_
  rw [pow_succ (sqrt a) 2, sq_sqrt hp.le]
  field_simp

private theorem id_integrable : Integrable (fun y : ℝ ↦ y) Q := by
  simpa using integrable_pow_expMeasure (r := 1) one_pos 1

theorem bulkOne_memLp_three : MemLp (fun y ↦ 1 - y) 3 Q := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have h4 : MemLp (fun y : ℝ ↦ y) 4 Q := by
    apply (integrable_norm_rpow_iff (by fun_prop) (by norm_num) (by simp)).mp
    simp [Real.norm_eq_abs, Even.pow_abs (by decide : Even (4:ℕ))]
  exact (memLp_const 1).sub (h4.mono_exponent (by norm_num))

theorem bulkOne_centered : (∫ y, 1 - y ∂Q) = 0 := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  rw [integral_sub (integrable_const 1) id_integrable, integral_id_expMeasure one_pos]
  simp

theorem bulkOne_second : (∫ y, (1 - y)^2 ∂Q) = 1 := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have h (y : ℝ) : (1 - y)^2 = y^2 - 2*y + 1 := by ring
  simp_rw [h]
  have h2 := integrable_pow_expMeasure (r := 1) one_pos 2
  have hi := id_integrable.const_mul 2
  have hsub : Integrable (fun x : ℝ ↦ x ^ 2 - 2 * x) Q := h2.sub hi
  rw [integral_add hsub (integrable_const _), integral_sub h2 hi,
    integral_const_mul, integral_id_expMeasure one_pos, integral_pow_expMeasure one_pos]
  norm_num [Nat.factorial]

theorem weighted_kernel_bound {x : ℝ} (hx : 0 < x) : x * |kernel x| ≤ 1 := by
  have he := exp_pos (-x)
  have hg : 0 < 1 - exp (-x) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_lt_zero.mpr hx))
  have hk : kernel x ≤ 0 := log_nonpos hg.le (sub_le_self _ he.le)
  have hh := log_le_sub_one_of_pos (inv_pos.mpr hg)
  rw [Real.log_inv] at hh
  rw [abs_of_nonpos hk]
  refine (mul_le_mul_of_nonneg_left hh hx.le).trans ?_
  have he' := mul_le_mul_of_nonneg_right (add_one_le_exp x) he.le
  rw [← exp_add, add_neg_cancel, exp_zero] at he'
  rw [show (1 - exp (-x))⁻¹ - 1 = exp (-x) / (1 - exp (-x)) by field_simp; ring,
    ← mul_div_assoc, div_le_iff₀ hg]
  linarith

private theorem weighted_kernel_integral (ha : 0 < a) :
    |∫ y, y * kernel (a * y) ∂Q| ≤ 1 / a := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  refine (abs_integral_le_integral_abs).trans ?_
  have hu : ∀ᵐ y ∂Q, |y * kernel (a * y)| ≤ 1 / a := by
    filter_upwards [ae_pos_expMeasure 1] with y hy
    rw [abs_mul, abs_of_pos hy, le_div_iff₀ ha]
    linarith only [weighted_kernel_bound (mul_pos ha hy)]
  simpa using integral_mono_of_nonneg (ae_of_all _ fun _ ↦ abs_nonneg _)
    (integrable_const (1/a)) hu

private theorem raw_overlap (ha : 0 < a) :
    |∫ y, (1 - y) * (kernel (a * y) + center (1 / a)) ∂Q| ≤ (deriv psi 1 + 1) / a := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hk : MemLp (fun y ↦ kernel (a * y)) 2 Q := by
    simpa using memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 2
  have h₁ := hk.integrable (by norm_num)
  have h₂ : Integrable (fun y ↦ y * kernel (a * y)) Q :=
    (memLp_id_expMeasure one_pos).integrable_mul hk
  have h₃ : Integrable (fun y ↦ kernel (a * y) - y * kernel (a * y)) Q := h₁.sub h₂
  have h₄ : Integrable (fun y ↦ 1 - y) Q := (integrable_const 1).sub id_integrable
  have h (y : ℝ) : (1 - y) * (kernel (a * y) + center (1 / a)) =
      (kernel (a * y) - y * kernel (a * y)) + (1 - y) * center (1 / a) := by ring
  simp_rw [h]
  rw [integral_add h₃ (h₄.mul_const _), integral_sub h₁ h₂, integral_mul_const,
    bulkOne_centered, zero_mul, add_zero, kernel_mean ha, add_div]
  refine (abs_sub _ _).trans (add_le_add ?_ (weighted_kernel_integral ha))
  rw [abs_neg, abs_of_nonneg (center_bounds ha).1]
  exact (center_bounds ha).2

theorem scoreOne_bulk : ∃ C > (0 : ℝ), ∀ a : ℝ, 1 ≤ a →
    |∫ y, (1 - y) * scoreOne a y ∂Q| ≤ C / sqrt a := by
  have hi := info_pos
  have hn : 0 ≤ deriv psi 1 := by
    simpa using (center_bounds one_pos).1.trans (center_bounds one_pos).2
  refine ⟨(deriv psi 1 + 1) / sqrt info, by positivity, ?_⟩
  intro a ha
  have hp := one_pos.trans_le ha
  have h (y : ℝ) : (1 - y) * scoreOne a y =
      sqrt a * ((1 - y) * (kernel (a * y) + center (1 / a))) / sqrt info := by
    unfold scoreOne
    ring
  simp_rw [h]
  rw [integral_div, integral_const_mul, abs_div, abs_mul, abs_of_nonneg (sqrt_nonneg _),
    abs_of_nonneg (sqrt_nonneg _)]
  refine (div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_left (raw_overlap hp) (sqrt_nonneg _)) (sqrt_nonneg _)).trans_eq ?_
  field_simp
  rw [sq_sqrt hp.le]

end Asymptotics.GenBetaRidge
end
