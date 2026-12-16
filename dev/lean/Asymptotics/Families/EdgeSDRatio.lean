module

public import Asymptotics.Families.EdgeSDCorners
public import Asymptotics.Families.EdgeSDGamma

set_option linter.style.header false

/-! # Shape dependence of the SD constraint

Write H and J for the first two raw moments. For both unit half laws
J / H² decreases strictly as shape increases. The coefficient of the
cross term in the SD constraint therefore increases strictly. Its
only zeros are GED shape one and Student df four.

## Deviations

Shapes are fixed and finite. The Student result assumes df above two.
-/

public section

open Real Set MeasureTheory
namespace Asymptotics.ThinEdge

variable {v : ℝ}

private theorem ratio_lt {μ ν : Measure ℝ}
    (hμ : 0 < ∫ x, x ∂μ) (hν : 0 < ∫ x, x ∂ν)
    (hμ' : 0 < (∫ x, x ^ 2 ∂μ) - (∫ x, x ∂μ) ^ 2)
    (hν' : 0 < (∫ x, x ^ 2 ∂ν) - (∫ x, x ∂ν) ^ 2)
    (h : (∫ x, x ^ 2 ∂ν) / (∫ x, x ∂ν) ^ 2 < (∫ x, x ^ 2 ∂μ) / (∫ x, x ∂μ) ^ 2) :
    sdRatio μ < sdRatio ν := by
  rw [div_lt_div_iff₀ (sq_pos_of_pos hν) (sq_pos_of_pos hμ)] at h
  simp only [sdRatio, sub_lt_sub_iff_right, div_lt_div_iff₀ hμ' hν']
  linarith only [h]

private theorem power_ratio (hv : 0 < v) :
    (∫ x, x ^ 2 ∂halfLaw (power (powerScale v) v) (powerScale v)) /
      (∫ x, x ∂halfLaw (power (powerScale v) v) (powerScale v)) ^ 2 =
      gammaSpread (1 / v) (1 / v) := by
  have h₁ := Gamma_pos_of_pos (show 0 < 1 / v by positivity)
  have h₂ := Gamma_pos_of_pos (show 0 < 2 / v by positivity)
  rw [power_mean hv, power_second hv, gammaSpread,
    show 1 / v + 1 / v = 2 / v by ring, show 2 / v + 1 / v = 3 / v by ring, powerScale,
    add_comm 1 (1 / v), Gamma_add_one (by positivity)]
  field_simp

private theorem student_ratio (hv : 2 < v) :
    (∫ x, x ^ 2 ∂halfLaw (student (studentScale v) v) (studentScale v)) /
      (∫ x, x ∂halfLaw (student (studentScale v) v) (studentScale v)) ^ 2 =
      π / 2 * gammaSpread ((v - 2) / 2) (1 / 2) := by
  have hp : 0 < v := by linarith
  have h₁ : 0 < v - 1 := by linarith
  have h₂ : 0 < v - 2 := by linarith
  have hg := Gamma_pos_of_pos (show 0 < (v - 1) / 2 by positivity)
  have hg' := Gamma_pos_of_pos (show 0 < (v - 2) / 2 by positivity)
  rw [student_mean (by linarith : 1 < v), student_second hv, gammaSpread,
    show (v - 2) / 2 + 1 / 2 = (v - 1) / 2 by ring,
    show (v - 1) / 2 + 1 / 2 = v / 2 by ring, studentScale,
    show (v + 1) / 2 = (v - 1) / 2 + 1 by ring, Gamma_add_one (by positivity),
    show v / 2 = (v - 2) / 2 + 1 by ring, Gamma_add_one (by positivity)]
  simp only [div_pow, mul_pow, sq_sqrt (show 0 ≤ π * v by positivity)]
  field_simp

theorem power_sdRatio_strict :
    StrictMonoOn (fun v ↦ sdRatio (halfLaw (power (powerScale v) v) (powerScale v))) (Ioi 0) := by
  intro v hv w hw h
  apply ratio_lt (power_mean_pos hv) (power_mean_pos hw)
    (power_variance_pos hv) (power_variance_pos hw)
  rw [power_ratio hv, power_ratio hw]
  have hp := one_div_lt_one_div_of_lt (show 0 < v from hv) h
  have hv' := one_div_pos.mpr (show 0 < v from hv)
  have hw' := one_div_pos.mpr (show 0 < w from hw)
  apply gammaSpread_lt hw' hw' hv' hv'
  · intro k
    linarith only [mul_le_mul_of_nonneg_right hp.le (Nat.cast_nonneg k)]
  linarith only [hp]

theorem student_sdRatio_strict :
    StrictMonoOn (fun v ↦ sdRatio (halfLaw (student (studentScale v) v) (studentScale v)))
      (Ioi 2) := by
  intro v hv w hw h
  apply ratio_lt (student_mean_pos hv) (student_mean_pos hw)
    (student_variance_pos hv) (student_variance_pos hw)
  rw [student_ratio hv, student_ratio hw]
  apply mul_lt_mul_of_pos_left _ (by positivity)
  apply gammaSpread_lt (half_pos (sub_pos.mpr hw)) (by norm_num)
    (half_pos (sub_pos.mpr hv)) (by norm_num)
  · intro k
    linarith only [h]
  linarith only [h]

theorem power_sdRatio_eq_zero_iff (hv : 0 < v) :
    sdRatio (halfLaw (power (powerScale v) v) (powerScale v)) = 0 ↔ v = 1 := by
  constructor
  · intro h
    exact power_sdRatio_strict.injOn hv (mem_Ioi.mpr one_pos)
      (h.trans power_sdRatio_one.symm)
  · rintro rfl
    exact power_sdRatio_one

theorem student_sdRatio_eq_zero_iff (hv : 2 < v) :
    sdRatio (halfLaw (student (studentScale v) v) (studentScale v)) = 0 ↔ v = 4 := by
  constructor
  · intro h
    exact student_sdRatio_strict.injOn hv (mem_Ioi.mpr (by norm_num : (2 : ℝ) < 4))
      (h.trans student_sdRatio_four.symm)
  · rintro rfl
    exact student_sdRatio_four

end Asymptotics.ThinEdge
