module

public import Asymptotics.Families.BroadStudentJoint
public import Asymptotics.Families.BroadCenter

set_option linter.style.header false

/-! # Centering the Student shape score

For shapes between v / 2 and 2 v, the logarithm in the shape derivative
costs at most a power v / 8 of the kernel base. This leaves an integrable
Student kernel of exponent 1 / 2 + v / 8, uniformly over the interval.

## Deviations

The log normalizer is differentiated through the integral at a positive
shape. Its derivative is expressed as an expectation under the half law.
-/

public section

open Real Set MeasureTheory
namespace Asymptotics.ThinEdge

variable {v : ℝ}

private theorem stuShape_bound (hv : 0 < v) {u : ℝ} (hu : u ∈ Icc (v / 2) (2 * v))
    {t : ℝ} (ht : 0 < t) (x : ℝ) :
    |stuShape u x| ≤ (1 / (2 * t) + (2 * v + 1) / v) * (1 + x^2 / u) ^ t := by
  have hu' := (half_pos hv).trans_le hu.1
  have hy : 1 ≤ 1 + x^2 / u := le_add_of_nonneg_right (by positivity)
  rw [add_mul, stuShape]
  apply (abs_add_le _ _).trans
  apply add_le_add
  · rw [abs_div, abs_neg, abs_of_nonneg (log_nonneg hy), abs_of_pos two_pos]
    apply (div_le_div_of_nonneg_right (log_le_rpow_div (zero_le_one.trans hy) ht)
      zero_le_two).trans_eq
    ring
  rw [abs_of_nonneg (by positivity)]
  apply le_trans _ (le_mul_of_one_le_right (by positivity) (one_le_rpow hy ht.le))
  apply le_trans (b := (u + 1) / (2 * u))
  · rw [div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith only [mul_nonneg (show 0 ≤ u + 1 by positivity) (sq_nonneg u)]
  exact (div_le_div_of_nonneg_right (add_le_add_left hu.2 1) (by positivity)).trans
    (div_le_div_of_nonneg_left (by positivity) hv (by linarith [hu.1]))

theorem student_center_envelope (hv : 0 < v) :
    ∃ H : ℝ → ℝ, IntegrableOn H (Ioi 0) ∧
      ∀ u ∈ Icc (v / 2) (2 * v), ∀ x, 0 < x → |exp (-stuPhi u x) * stuShape u x| ≤ H x := by
  let t := v / 8
  let a := 1 / 2 + t
  let C := 1 / (2 * t) + (2 * v + 1) / v
  have ht : 0 < t := by unfold t; positivity
  have ha : 1 / 2 < a := lt_add_of_pos_right _ ht
  have hC : 0 < C := by unfold C; positivity
  have hm := Face.StudentT.student_kernel_integral ha (inv_pos.mpr (mul_pos two_pos hv))
  have hg := Gamma_pos_of_pos (sub_pos.mpr ha)
  have hg' := Gamma_pos_of_pos (show 0 < a by linarith)
  have hi := Integrable.of_integral_ne_zero (hm.trans_ne (by positivity))
  refine ⟨_, hi.restrict.const_mul C, ?_⟩
  intro u hu x _
  have hu' := (half_pos hv).trans_le hu.1
  have hy : 1 ≤ 1 + x^2 / u := le_add_of_nonneg_right (by positivity)
  have hy' := zero_lt_one.trans_le hy
  have hφ : exp (-stuPhi u x) = (1 + x^2 / u) ^ (-((u + 1) / 2)) := by
    rw [stuPhi, rpow_def_of_pos hy']
    congr 1
    ring
  rw [abs_mul, abs_of_pos (exp_pos _)]
  apply (mul_le_mul_of_nonneg_left (stuShape_bound hv hu ht x) (exp_pos _).le).trans
  rw [hφ, mul_left_comm, ← rpow_add hy']
  apply mul_le_mul_of_nonneg_left _ hC.le
  apply le_trans (b := (1 + x^2 / u) ^ (-a))
  · exact rpow_le_rpow_of_exponent_le hy (by unfold a t; linarith [hu.1])
  rw [← div_eq_inv_mul]
  exact rpow_le_rpow_of_nonpos (by positivity)
    (add_le_add_right (div_le_div_of_nonneg_left (sq_nonneg x) hu' hu.2) 1)
    (by linarith)

theorem student_center (hv : 0 < v) :
    HasDerivAt (fun w ↦ log (studentScale w))
      (-(∫ x, stuShape v x ∂halfLaw (student (studentScale v) v) (studentScale v))) v := by
  apply center_deriv (φ := stuPhi) (g := stuShape) hv (fun _ hu ↦ studentScale_pos hu)
    (student_density (studentScale_pos hv) v) _ (fun _ hu ↦ student_inv_mass hu) _
    (stuShape_measurable v) (fun _ hu x _ ↦ stuShape_deriv hu x) (student_center_envelope hv)
  · unfold stuPhi
    fun_prop (disch := intros; positivity)
  · intro u _
    unfold stuPhi
    fun_prop

end Asymptotics.ThinEdge
