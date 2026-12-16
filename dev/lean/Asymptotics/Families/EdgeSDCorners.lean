module

public import Asymptotics.Families.EdgeSD
public import Asymptotics.Families.EdgeSDVariance
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

/-! # Vanishing linear displacement at two fixed shapes

The unit half-Laplace law and the unit half-Student law with four
degrees of freedom both have mean one and second raw moment two.
Their fixed-SD equation reduces to the unit circle in the widths.

## Deviations

These are two instances of a vanishing linear term. The statements
do not classify all shapes for which the term vanishes.
-/

public section

open MeasureTheory Real
namespace Asymptotics.ThinEdge

private theorem gamma_at_two : Gamma 2 = 1 := by
  simp

theorem power_sdRatio_one :
    sdRatio (halfLaw (power (powerScale 1) 1) (powerScale 1)) = 0 := by
  have h₃ : Gamma 3 = 2 := by
    rw [show (3 : ℝ) = 2 + 1 by norm_num, Gamma_add_one (by norm_num), gamma_at_two, mul_one]
  simp only [sdRatio, power_second one_pos, power_mean one_pos]
  norm_num [powerScale, gamma_at_two, h₃]

private theorem studentScale_four : studentScale 4 = 3 / 4 := by
  rw [studentScale, show ((4 : ℝ) + 1) / 2 = 1 / 2 + 1 + 1 by norm_num,
    Gamma_add_one (by norm_num), Gamma_add_one (by norm_num), Gamma_one_half_eq,
    show (4 : ℝ) / 2 = 2 by norm_num, gamma_at_two, sqrt_mul pi_pos.le,
    show sqrt 4 = 2 by rw [show (4 : ℝ) = 2 ^ 2 by norm_num, sqrt_sq (by norm_num)]]
  have hp := sqrt_pos.mpr pi_pos
  field_simp
  ring

theorem student_sdRatio_four :
    sdRatio (halfLaw (student (studentScale 4) 4) (studentScale 4)) = 0 := by
  simp only [sdRatio, student_second (by norm_num : (2 : ℝ) < 4),
    student_mean (by norm_num : (1 : ℝ) < 4)]
  norm_num [studentScale_four]

end Asymptotics.ThinEdge
