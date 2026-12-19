module

public import Asymptotics.Families.GB2CubicCovariance

set_option linter.style.header false

/-! # Cancellation in the mean of a translated smoothing layer

After shifting the integration variable, only the sharp density moves.
It is globally Lipschitz, and the integral of the untranslated layer
is proportional to the square of its width.

## Deviations

The estimate uses the true two-sided law centered at zero.
-/

@[expose] public section
open Real MeasureTheory
namespace Asymptotics.GB2Cubic
open GB2DoubleParetoEnvelope LeftGB2DoubleParetoMoment LeftGB2DoubleParetoDrift
noncomputable section

variable {A B u : ℝ}

def mass : ℝ := ∫ x, kernel x

theorem mass_pos : 0 < mass := by
  simpa [mass] using kernel_pow_integral_pos (k := 1) one_pos

theorem layer_integrable (hu : 0 ≤ u) : Integrable (layer u) := by
  have h := bump_integrable one_pos one_pos hu
  simp only [show bump 1 1 u = fun x ↦ (1+1) * layer u x from funext (bump_eq 1 1 u)] at h
  simpa [← mul_assoc] using h.const_mul ((1+1 : ℝ)⁻¹)

theorem layer_integral (hu : 0 ≤ u) : (∫ x, layer u x) = u^2 * mass := by
  unfold layer mass
  rw [integral_const_mul, Measure.integral_comp_div kernel, abs_of_nonneg hu, smul_eq_mul]
  ring

private theorem log_lip (hA : 0 < A) (hB : 0 < B) (x y : ℝ) :
    |limitLog A B 0 x - limitLog A B 0 y| ≤ (A+B) * |x-y| := by
  have hl := abs_max_sub_max_le_abs (-y) (-x) 0
  rw [neg_sub_neg] at hl
  have hr := abs_max_sub_max_le_abs y x 0
  rw [abs_sub_comm y] at hr
  rw [show limitLog A B 0 x - limitLog A B 0 y =
    A * (max (-y) 0 - max (-x) 0) + B * (max y 0 - max x 0) by
      unfold limitLog; simp only [zero_sub, sub_zero]; ring, add_mul]
  apply (abs_add_le _ _).trans
  rw [abs_mul, abs_mul, abs_of_pos hA, abs_of_pos hB]
  exact add_le_add (mul_le_mul_of_nonneg_left hl hA.le) (mul_le_mul_of_nonneg_left hr hB.le)

theorem density_lip (hA : 0 < A) (hB : 0 < B) (x y : ℝ) :
    |exp (limitLog A B 0 x) - exp (limitLog A B 0 y)| ≤ peak A B * ((A+B) * |x-y|) := by
  have hh (x y : ℝ) : exp (limitLog A B 0 x) - exp (limitLog A B 0 y) ≤
      peak A B * ((A+B) * |x-y|) := by
    let a := limitLog A B 0 x
    let b := limitLog A B 0 y
    have he := mul_le_mul_of_nonneg_left (add_one_le_exp (b-a)) (exp_pos a).le
    rw [← exp_add, add_sub_cancel] at he
    refine le_trans (b := exp a * (a-b)) ?_ ?_
    · change exp a - exp b ≤ _
      linarith only [he]
    · exact (mul_le_mul_of_nonneg_left ((le_abs_self _).trans (log_lip hA hB x y))
        (exp_pos a).le).trans (mul_le_mul_of_nonneg_right (density_le hA hB x) (by positivity))
  exact abs_sub_le_iff.mpr ⟨hh x y, by rw [abs_sub_comm x]; exact hh y x⟩

def meanLayer (A B m u : ℝ) := ∫ x, layer u (x-m) ∂law A B

private def shifted (A B m u x : ℝ) := exp (limitLog A B 0 (x+m)) * layer u x

private theorem mean_shift (A B m u : ℝ) : meanLayer A B m u = ∫ x, shifted A B m u x := by
  rw [meanLayer, law_integral, ← integral_add_right_eq_self
    (fun x ↦ exp (limitLog A B 0 x) * layer u (x-m)) m]
  simp [shifted]

private theorem shifted_int (hA : 0 < A) (hB : 0 < B) (hu : 0 ≤ u) (m : ℝ) :
    Integrable (shifted A B m u) := by
  have hm : Measurable (shifted A B m u) :=
    ((continuous_exp.comp ((continuous_limit A B 0).comp (continuous_id.add
      (continuous_const (y := m))))).measurable).mul (layer_measurable _)
  apply ((layer_integrable hu).const_mul (peak A B)).mono' hm.aestronglyMeasurable
  filter_upwards with x
  rw [shifted, norm_of_nonneg (mul_nonneg (exp_pos _).le (layer_bounds hu x).1)]
  exact mul_le_mul_of_nonneg_right (density_le hA hB _) (layer_bounds hu x).1

theorem mean_bound (hA : 0 < A) (hB : 0 < B) (hu : 0 ≤ u) (m : ℝ) :
    meanLayer A B m u ≤ peak A B * (u^2 * mass) := by
  rw [mean_shift, ← layer_integral hu, ← integral_const_mul]
  apply integral_mono (shifted_int hA hB hu m) ((layer_integrable hu).const_mul _)
  intro x
  exact mul_le_mul_of_nonneg_right (density_le hA hB _) (layer_bounds hu x).1

theorem mean_diff (hA : 0 < A) (hB : 0 < B) (hu : 0 ≤ u) (m : ℝ) :
    |meanLayer A B m u - meanLayer A B 0 u| ≤ peak A B * ((A+B) * |m|) * (u^2 * mass) := by
  rw [mean_shift, mean_shift, ← integral_sub (shifted_int hA hB hu m)
    (shifted_int hA hB hu 0), ← layer_integral hu, ← integral_const_mul]
  apply abs_integral_le_integral_abs.trans
  apply integral_mono ((shifted_int hA hB hu m).sub (shifted_int hA hB hu 0)).abs
    ((layer_integrable hu).const_mul _)
  intro x
  simp only [Pi.sub_apply, shifted, add_zero, ← sub_mul, abs_mul,
    abs_of_nonneg (layer_bounds hu x).1]
  exact mul_le_mul_of_nonneg_right (by simpa using density_lip hA hB (x+m) x)
    (layer_bounds hu x).1

end
end Asymptotics.GB2Cubic
end
