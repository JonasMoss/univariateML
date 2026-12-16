module

public import Asymptotics.Families.TukeyWideMoments
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-! # Tukey square-root likelihood ratios and Hellinger distance

An expectation under the true law sees the squared difference of
square-root densities only on the positive set of the true density.
The full Hellinger distance also counts every newly supported region.

## Deviations

The true shape is strictly below one. The candidate can be uniform.
-/
@[expose] public section

open Real Set MeasureTheory
namespace Asymptotics.TukeyLambdaRegular

variable {p q : V}

/-- The square-root ratio error misses exactly the candidate mass on
the zero set of the true density. -/
theorem ratio_sq_decomposition (hp : p ∈ wideDomain) (hq : q ∈ wideDomain) (x : ℝ) :
    density x p * (ratio p q x - ratio p p x)^2 +
      (if density x p = 0 then density x q else 0) =
      (Real.sqrt (density x p) - Real.sqrt (density x q))^2 := by
  by_cases hx : density x p = 0
  · simp [hx,Real.sq_sqrt (density_nonneg_wide hq x)]
  have hpos := lt_of_le_of_ne' (density_nonneg_wide hp x) hx
  have hne := (Real.sqrt_pos.mpr hpos).ne'
  rw [ite_eq_right hx,add_zero,ratio,ratio,div_self hx,Real.sqrt_one,
    Real.sqrt_div (density_nonneg_wide hq x)]
  calc
    _ = (Real.sqrt (density x p) *
          (Real.sqrt (density x q) / Real.sqrt (density x p) - 1))^2 := by
        rw [mul_pow,Real.sq_sqrt hpos.le]
    _ = _ := by rw [mul_sub,mul_div_cancel₀ _ hne,mul_one,sub_sq_comm]

theorem ratio_sq_gap (hp : p ∈ wideDomain) (hl : p 2 < 1) (hq : q ∈ wideDomain) :
    Integrable (fun x ↦ (ratio p q x - ratio p p x)^2) (law p) ∧
      (∫ x, (ratio p q x - ratio p p x)^2 ∂law p) ≤ 2 * (1 - ∫ x, ratio p q x ∂law p) := by
  obtain ⟨hi,he⟩ := wide_hellinger_identity hp hq
  have hle (x : ℝ) : density x p * (ratio p q x - ratio p p x)^2 ≤
      (Real.sqrt (density x p) - Real.sqrt (density x q))^2 := by
    rw [←ratio_sq_decomposition hp hq x]
    exact le_add_of_nonneg_right (ite_nonneg (density_nonneg_wide hq x) le_rfl)
  have hm : Measurable (fun x ↦ density x p * (ratio p q x - ratio p p x)^2) :=
    (fitted_density_measurable hp).mul
      (((boundedTruth_ratio_measurable hp hq).sub
        (boundedTruth_ratio_measurable hp hp)).pow_const 2)
  have hI := hi.mono' hm.aestronglyMeasurable (ae_of_all _ fun x ↦ by
    rw [Real.norm_of_nonneg (mul_nonneg (density_nonneg_wide hp x) (sq_nonneg _))]
    exact hle x)
  refine ⟨(wide_withDensity_integrable_iff hp hl _).mpr hI,?_⟩
  rw [law,integral_withDensity_eq_integral_toReal_smul
    (fitted_density_measurable hp).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_nonneg_wide hp _),smul_eq_mul]
  exact (integral_mono hI hi hle).trans_eq he

end Asymptotics.TukeyLambdaRegular
