module

public import Asymptotics.Families.EdgeMomentMean
import all Asymptotics.Families.BroadPowerScale
import all Asymptotics.Families.BroadStudentScale
import Mathlib.Probability.Moments.Variance

set_option linter.style.header false

/-! # Second moments and positive variance of the unit half laws

The GED second moment follows from the gamma integral. For Student,
multiplication by the squared observation produces a difference of
kernels with consecutive exponents. In both families absolute continuity
rules out zero variance.

## Deviations

All moments are computed in oriented unit broad-scale coordinates.
The Student second moment requires more than two degrees of freedom.
-/

public section

open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.ThinEdge

variable {v : ℝ}

theorem power_second (hv : 0 < v) :
    (∫ x, x ^ 2 ∂halfLaw (power (powerScale v) v) (powerScale v)) =
      powerScale v * (1 / v * Gamma (3 / v)) := by
  simpa only [rpow_two, show (2 : ℝ) + 1 = 3 by norm_num] using
    power_moment hv (by norm_num : (-1 : ℝ) < 2)

private theorem student_second_kernels (hv : 0 < v) (x : ℝ) :
    halfDensity (student (studentScale v) v) (studentScale v) x * x ^ 2 =
      studentScale v * v *
        (kernel v ((v - 1) / 2) x - kernel v ((v - 1) / 2 + 1) x) := by
  have hp : 0 < 1 + v⁻¹ * x ^ 2 := by positivity
  have h (a : ℝ) : kernel v (a + 1) x = kernel v a x / (1 + v⁻¹ * x ^ 2) := by
    unfold kernel
    rw [neg_add, ← sub_eq_add_neg, rpow_sub_one hp.ne']
  have h₀ : exp (-((v + 1) / 2 * log (1 + x ^ 2 / v))) =
      kernel v ((v - 1) / 2 + 1) x := by
    rw [kernel, rpow_def_of_pos hp, ← div_eq_inv_mul]
    congr 1
    ring
  rw [student_density (studentScale_pos hv), h₀, h]
  field_simp
  ring

theorem student_second (hv : 2 < v) :
    (∫ x, x ^ 2 ∂halfLaw (student (studentScale v) v) (studentScale v)) = v / (v - 2) := by
  have hp : 0 < v := by linarith
  let a := (v - 1) / 2
  have ha : 1 / 2 < a := by unfold a; linarith
  have hs := studentScale_pos hp
  have hi (b : ℝ) (hb : 1 / 2 < b) :
      Integrable (kernel v b) (volume.restrict (Ioi 0)) := by
    have h₁ := Gamma_pos_of_pos (sub_pos.mpr hb)
    have h₂ := Gamma_pos_of_pos (show 0 < b by linarith)
    exact Integrable.of_integral_ne_zero ((kernel_mass hp hb).trans_ne (by positivity))
  have hD : Continuous (halfDensity (student (studentScale v) v) (studentScale v)) :=
    continuous_const.mul (continuous_exp.comp
      ((student_cont hs hp).comp (continuous_const.mul continuous_id)).neg)
  have hn (x : ℝ) : 0 ≤ halfDensity (student (studentScale v) v) (studentScale v) x :=
    (mul_pos hs (exp_pos _)).le
  have hm : studentScale v * (∫ x in Ioi (0 : ℝ), kernel v (a + 1) x) = 1 := by
    have hg := Gamma_pos_of_pos (show 0 < v / 2 by positivity)
    have hg' := Gamma_pos_of_pos (show 0 < (v + 1) / 2 by positivity)
    rw [kernel_mass hp (by linarith : 1 / 2 < a + 1),
      show a + 1 = (v + 1) / 2 by unfold a; ring, studentScale,
      show (v + 1) / 2 - 1 / 2 = v / 2 by ring]
    field_simp
  rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hD.measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (hn _), smul_eq_mul, student_second_kernels hp]
  rw [integral_const_mul, integral_sub (hi a ha) (hi (a + 1) (by linarith))]
  rw [kernel_succ hp ha] at hm ⊢
  have h₁ : 0 < v - 1 := by linarith
  have h₂ : 0 < v - 2 := by linarith
  unfold a at hm ⊢
  field_simp at hm ⊢
  linear_combination hm

private theorem half_variance_pos {L : ℝ → ℝ} {c : ℝ}
    [IsProbabilityMeasure (halfLaw L c)] (h : 0 < ∫ x, x ^ 2 ∂halfLaw L c) :
    0 < (∫ x, x ^ 2 ∂halfLaw L c) - (∫ x, x ∂halfLaw L c) ^ 2 := by
  have hX : MemLp (fun x : ℝ ↦ x) 2 (halfLaw L c) :=
    (memLp_two_iff_integrable_sq measurable_id.aestronglyMeasurable).mpr
      (Integrable.of_integral_ne_zero h.ne')
  have hvar := variance_eq_sub hX
  simp only [Pi.pow_apply] at hvar
  rw [← hvar]
  apply (variance_nonneg _ _).lt_of_ne
  intro he
  have heq := ae_eq_integral_of_variance_eq_zero hX he.symm
  have hne : ∀ᵐ x ∂halfLaw L c, x ≠ ∫ y, y ∂halfLaw L c := by
    apply (withDensity_absolutelyContinuous _ _).ae_le
    change ∀ᵐ x ∂volume.restrict (Ioi (0 : ℝ)), x ≠ ∫ y, y ∂halfLaw L c
    rw [ae_iff]
    simp
  obtain ⟨_, h₀, h₁⟩ := (heq.and hne).exists
  exact h₁ h₀

theorem power_variance_pos (hv : 0 < v) :
    0 < (∫ x, x ^ 2 ∂halfLaw (power (powerScale v) v) (powerScale v)) -
      (∫ x, x ∂halfLaw (power (powerScale v) v) (powerScale v)) ^ 2 := by
  let _ := power_probability hv
  apply half_variance_pos
  rw [power_second hv]
  exact mul_pos (powerScale_pos hv) (mul_pos (by positivity) (Gamma_pos_of_pos (by positivity)))

theorem student_variance_pos (hv : 2 < v) :
    0 < (∫ x, x ^ 2 ∂halfLaw (student (studentScale v) v) (studentScale v)) -
      (∫ x, x ∂halfLaw (student (studentScale v) v) (studentScale v)) ^ 2 := by
  have hp : 0 < v := by linarith
  let _ := student_probability hp
  apply half_variance_pos
  rw [student_second hv]
  exact div_pos hp (sub_pos.mpr hv)

end Asymptotics.ThinEdge
