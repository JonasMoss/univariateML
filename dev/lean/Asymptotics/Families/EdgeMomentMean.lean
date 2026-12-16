module

public import Asymptotics.Families.EdgeDensity
import all Asymptotics.Families.BroadPowerScale
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Unit half-law means in the held-mean constraint

The power moment follows from the gamma integral. For Student the
first moment is the boundary term of a kernel with exponent shifted
by one. These positive constants enter the broad-scale equation.

## Deviations

The means use the oriented unit broad-scale chart. The Student
formula holds for df greater than one. The finite-variance fitting
application uses df greater than two.
-/

public section

open Real Set MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {v : ℝ}

theorem power_mean (hv : 0 < v) :
    (∫ x, x ∂halfLaw (power (powerScale v) v) (powerScale v)) =
      powerScale v * (1 / v * Gamma (2 / v)) := by
  simpa [one_add_one_eq_two] using power_moment hv (by norm_num : (-1 : ℝ) < 1)

theorem power_mean_pos (hv : 0 < v) :
    0 < ∫ x, x ∂halfLaw (power (powerScale v) v) (powerScale v) := by
  rw [power_mean hv]
  exact mul_pos (powerScale_pos hv) (mul_pos (by positivity) (Gamma_pos_of_pos (by positivity)))

theorem student_mean (hv : 1 < v) :
    (∫ x, x ∂halfLaw (student (studentScale v) v) (studentScale v)) =
      studentScale v * v / (v - 1) := by
  have hp : 0 < v := zero_lt_one.trans hv
  have hc := studentScale_pos hp
  have hm : Measurable (halfDensity (student (studentScale v) v) (studentScale v)) := by
    rw [funext (student_density hc v)]
    fun_prop
  rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  let K := studentScale v * v / (v - 1)
  let g := fun x : ℝ ↦ -K * (1 + x ^ 2 / v) ^ (-((v - 1) / 2))
  have ht : Tendsto g atTop (𝓝 0) := by
    have h : Tendsto (fun x : ℝ ↦ 1 + x ^ 2 / v) atTop atTop :=
      tendsto_atTop_mono (fun _ ↦ le_add_of_nonneg_left zero_le_one)
        ((tendsto_pow_atTop (by norm_num : 2 ≠ 0)).atTop_div_const hp)
    simpa [g, Function.comp_def] using
      ((tendsto_rpow_neg_atTop (by linarith : 0 < (v - 1) / 2)).comp h).const_mul (-K)
  let f := fun x : ℝ ↦ studentScale v * (1 + x ^ 2 / v)^(-((v + 1) / 2)) * x
  have hd (x : ℝ) : HasDerivAt g (f x) x := by
    have h := ((((hasDerivAt_pow 2 x).div_const v).const_add 1).rpow_const
      (p := -((v - 1) / 2)) (Or.inl (by positivity))).const_mul (-K)
    apply h.congr_deriv
    simp only [Nat.cast_ofNat, Nat.reduceSub, pow_one,
      show -((v - 1) / 2) - 1 = -((v + 1) / 2) by ring]
    unfold f K
    field_simp
  have he := integral_Ioi_of_hasDerivAt_of_nonneg' (a := 0) (g' := f) (fun x _ ↦ hd x)
    (fun x hx ↦ mul_nonneg (by positivity) (le_of_lt hx)) ht
  have heq (x : ℝ) : halfDensity (student (studentScale v) v) (studentScale v) x * x = f x := by
    unfold f
    rw [student_density hc v x, rpow_def_of_pos (by positivity), mul_neg, mul_comm (log _)]
  have hn (x : ℝ) : 0 ≤ halfDensity (student (studentScale v) v) (studentScale v) x :=
    (mul_pos hc (exp_pos _)).le
  simpa only [ENNReal.toReal_ofReal (hn _), smul_eq_mul, heq, g,
    zero_pow (by norm_num : 2 ≠ 0), zero_div, add_zero, one_rpow, mul_one, zero_sub, neg_neg]
    using he

theorem student_mean_pos (hv : 2 < v) :
    0 < ∫ x, x ∂halfLaw (student (studentScale v) v) (studentScale v) := by
  rw [student_mean (by linarith : 1 < v)]
  have hp : 0 < v := by linarith
  exact div_pos (mul_pos (studentScale_pos hp) hp) (by linarith)

end Asymptotics.ThinEdge
