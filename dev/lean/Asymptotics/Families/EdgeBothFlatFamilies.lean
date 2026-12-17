module

public import Asymptotics.Families.EdgeBothFlatKernel

set_option linter.style.header false

/-! # Joint broad flatness for power and Student half laws

The same derivative weight that controls joint curvature controls the
displaced score as long as the join displacement is bounded by one.

## Deviations

Shapes cover the lower fitting bounds as well as interior truths.
-/

public section

open MeasureTheory Filter Topology Real Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {v : ℝ}

theorem power_both_flat (hv : 1 ≤ v) (s : IIDSample P (powerHalf v)) :
    BothFlat s (fun u ↦ log (powerScale u)) powPhi v := by
  have hp := zero_lt_one.trans_le hv
  have h := power_regular hp
  have hc := powerScale_pos hp
  have hi := integrable_weight hc (power_family hp).cont (power_density hc v)
    h.meas h.lower h.weight
  let p := 3 * v
  have h₀ : 0 ≤ p := by unfold p; positivity
  refine h.both_flat (K := 1 + (2 : ℝ) ^ p) s (power_gradient hp) (power_joint_moments hp) hi ?_
  intro x hx y hy hxy
  have hx' : 0 ≤ x ^ p := by positivity
  have hb : y ^ p ≤ 2 ^ p * (1 + x ^ p) := by
    rcases le_total x 1 with h | h
    · exact (rpow_le_rpow hy (show y ≤ 2 by linarith) h₀).trans
        (le_mul_of_one_le_right (by positivity) (le_add_of_nonneg_right hx'))
    refine (rpow_le_rpow hy (show y ≤ 2 * x by linarith) h₀).trans ?_
    rw [mul_rpow (by norm_num) hx.le]
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_left zero_le_one) (by positivity)
  change 1 + y ^ p ≤ (1 + 2 ^ p) * (1 + x ^ p)
  rw [add_mul, one_mul]
  exact add_le_add (le_add_of_nonneg_right hx') hb

theorem student_both_flat (hv : 2 ≤ v) (s : IIDSample P (studentHalf v)) :
    BothFlat s (fun u ↦ log (studentScale u)) stuPhi v := by
  have hp := two_pos.trans_le hv
  have h := student_regular hp
  have hc := studentScale_pos hp
  have hi := integrable_weight hc (student_family hp).cont (student_density hc v)
    h.meas h.lower h.weight
  refine h.both_flat (K := 1 + log 3) s (student_gradient hp) (student_joint_moments hp) hi ?_
  intro x _ y hy hxy
  have hsq : 1 + y ^ 2 ≤ 3 * (1 + x ^ 2) := by
    nlinarith [sq_nonneg (1 - x), pow_le_pow_left₀ hy hxy 2]
  have hl := log_le_log (by positivity) hsq
  rw [log_mul (by norm_num) (by positivity)] at hl
  have ht : 0 ≤ log 3 := log_nonneg (by norm_num)
  have hu : 0 ≤ log (1 + x ^ 2) := log_nonneg (le_add_of_nonneg_right (sq_nonneg x))
  linarith only [hl, mul_nonneg ht hu]

end Asymptotics.ThinEdge
