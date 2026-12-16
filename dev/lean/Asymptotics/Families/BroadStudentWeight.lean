module

public import Asymptotics.Families.BroadInformation

set_option linter.style.header false

/-! # A common integrable Student weight for nearby shapes and scales

The denominator in the kernel base is the product of the shape and
the squared scale. It stays below v + 1 near truth, while the shape
stays above v / 2. Absorbing the squared logarithm costs only v / 8
in the exponent, leaving an integrable kernel on the whole half-line.

## Deviations

The envelope is local at each fixed positive shape. No positive moment
of the Student observation is assumed.
-/

public section

open Filter Topology Set Real MeasureTheory
namespace Asymptotics.ThinEdge

private theorem student_log_weight {v t : ℝ} (hv : 0 < v) (ht : 0 < t) (x : ℝ) :
    (1 + log (1 + x^2))^2 ≤
      (1 + v + 1 / t)^2 * (1 + (v + 1)⁻¹ * x^2)^(t + t) := by
  let y := 1 + (v + 1)⁻¹ * x^2
  have hy : 1 ≤ y := le_add_of_nonneg_right (by positivity)
  have hy' := zero_lt_one.trans_le hy
  have hscale : 1 + x^2 ≤ (v + 1) * y := by
    unfold y
    rw [mul_add, mul_one, ← mul_assoc, mul_inv_cancel₀ (by positivity), one_mul]
    linarith
  have hl := log_le_log (by positivity) hscale
  rw [log_mul (by positivity) hy'.ne'] at hl
  rw [rpow_add hy', ← sq, ← mul_pow]
  apply pow_le_pow_left₀ (add_nonneg zero_le_one (log_nonneg (le_add_of_nonneg_right
    (sq_nonneg _))))
  rw [add_mul, one_div, inv_mul_eq_div]
  have hfirst := le_mul_of_one_le_right (show 0 ≤ 1 + v by positivity) (one_le_rpow hy ht.le)
  linarith [log_le_sub_one_of_pos (show 0 < v + 1 by positivity), log_le_rpow_div hy'.le ht]

theorem student_weight {v : ℝ} (hv : 0 < v) :
    ∃ B : ℝ → ℝ, IntegrableOn B (Ioi 0) ∧ ∀ᶠ q in 𝓝 (jointPoint v).truth,
      ∀ x : ℝ, 0 < x →
      exp (-stuPhi (q 1) (x / exp (q 0))) * (1 + log (1 + x^2)) ^ 2 ≤ B x := by
  let t := v / 16
  let a := 1 / 2 + 2 * t
  have ht : 0 < t := by unfold t; positivity
  have ha : 1 / 2 < a := lt_add_of_pos_right _ (by positivity)
  have hm := Face.StudentT.student_kernel_integral ha
    (inv_pos.mpr (show 0 < v + 1 by positivity))
  have hg := Gamma_pos_of_pos (sub_pos.mpr ha)
  have hg' := Gamma_pos_of_pos (show 0 < a by linarith)
  have hi := Integrable.of_integral_ne_zero (hm.trans_ne (by positivity))
  refine ⟨_, hi.restrict.const_mul ((1 + v + 1 / t)^2), ?_⟩
  have hq : ∀ᶠ q in 𝓝 (jointPoint v).truth,
      v / 2 < q 1 ∧ exp (q 0)^2 * q 1 < v + 1 := by
    have hcoord := PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ)
    exact ((isOpen_lt continuous_const (hcoord 1)).inter
      (isOpen_lt ((hcoord 0).rexp.pow 2 |>.mul (hcoord 1)) continuous_const)).mem_nhds
      ⟨half_lt_self hv, by simp [jointPoint]⟩
  filter_upwards [hq] with q hq x _
  have hu := (half_pos hv).trans hq.1
  let y := 1 + (v + 1)⁻¹ * x^2
  have hy : 1 ≤ y := le_add_of_nonneg_right (by positivity)
  have hbase : y ≤ 1 + (x / exp (q 0))^2 / q 1 := by
    unfold y
    rw [div_pow, div_div, ← div_eq_inv_mul]
    exact add_le_add_right (div_le_div_of_nonneg_left (sq_nonneg x) (by positivity) hq.2.le) _
  have he : exp (-stuPhi (q 1) (x / exp (q 0))) ≤ y ^ (-((q 1 + 1) / 2)) := by
    rw [stuPhi, mul_comm, ← mul_neg, ← rpow_def_of_pos (by positivity)]
    exact rpow_le_rpow_of_nonpos (zero_lt_one.trans_le hy) hbase (by linarith)
  apply (mul_le_mul he (student_log_weight hv ht x) (sq_nonneg _) (by positivity)).trans
  rw [mul_left_comm, ← rpow_add (zero_lt_one.trans_le hy)]
  exact mul_le_mul_of_nonneg_left
    (rpow_le_rpow_of_exponent_le hy (by unfold a t; linarith [hq.1])) (sq_nonneg _)

end Asymptotics.ThinEdge
