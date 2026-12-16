module

public import Asymptotics.Families.EdgeMomentScore
public import Asymptotics.Families.BroadFamilies

set_option linter.style.header false

/-! # Local log-scale slopes for the two half laws

The clipped GED scale score is bounded by a constant times one plus
the observation raised to the held power. The Student scale score is
bounded even at degrees of freedom with infinite variance.

## Deviations

These bounds concern the broad likelihood in oriented units. Neither
the crossing cost nor the width normalizer is included.
-/

public section

open MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {v : ℝ}

private theorem clipped_power (hv : 0 < v) (x d : ℝ) (hd : |d| ≤ 1) :
    max (x - d) 0 ^ v ≤ 2 ^ v * (1 + |x ^ v|) := by
  have h : max (x - d) 0 ≤ 2 * max 1 x := by
    have hl := (abs_le.mp hd).1
    exact max_le (by linarith [le_max_left 1 x, le_max_right 1 x])
      (by linarith [le_max_left 1 x])
  refine (rpow_le_rpow (le_max_right _ _) h hv.le).trans ?_
  rw [mul_rpow (by norm_num) (by positivity)]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  rcases le_total x 1 with hx | hx
  · rw [max_eq_left hx, one_rpow]
    exact le_add_of_nonneg_right (abs_nonneg _)
  rw [max_eq_right hx]
  exact (le_abs_self _).trans (le_add_of_nonneg_left zero_le_one)

theorem power_scale_flat (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    ScaleFlat s (powPhi v) := by
  let _ := power_probability hv
  have hi := power_moment_integrable hv (by linarith : -1 < v)
  have hs : Continuous (Function.uncurry (powScore v)) := by
    unfold Function.uncurry powScore
    fun_prop (disch := intros; positivity)
  refine (power_scale hv).flat s (continuous_rpow_const hv.le) hs
    (fun r ↦ by simp [powScore, zero_rpow hv.ne']) (power_score_moments hv).2.1
    (H := fun x ↦ v * (2 ^ v * (1 + |x ^ v|)) * exp v + 1) ?_ ?_
  · exact ((((integrable_const 1).add hi.abs).const_mul _).const_mul _ |>.mul_const _).add
      (integrable_const 1)
  intro x d r hd hr
  rw [powScore]
  refine (abs_sub _ _).trans ?_
  rw [abs_of_nonneg (by positivity : 0 ≤ v * max (x - d) 0 ^ v * exp (-v * r)), abs_one]
  have he : exp (-v * r) ≤ exp v :=
    exp_le_exp.mpr (by nlinarith [(abs_le.mp hr).1])
  exact add_le_add_left (mul_le_mul (mul_le_mul_of_nonneg_left (clipped_power hv x d hd) hv.le)
    he (exp_pos _).le (by positivity)) _

theorem student_scale_flat (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    ScaleFlat s (stuPhi v) := by
  let _ := student_probability hv
  have hs : Continuous (Function.uncurry (stuScore v)) := by
    unfold Function.uncurry stuScore
    fun_prop (disch := intros; positivity)
  refine (student_scale hv).flat s (by unfold stuPhi; fun_prop (disch := intros; positivity))
    hs (fun r ↦ by simp [stuScore]) (student_score_moments hv).2.1 (integrable_const (v + 1 + 1)) ?_
  intro x d r _ _
  let y := max (x - d) 0
  have hu : (v + 1) * y ^ 2 / (v * exp r ^ 2 + y ^ 2) ≤ v + 1 :=
    (div_le_iff₀ (by positivity)).mpr
      (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (by positivity)) (by positivity))
  exact (abs_sub _ _).trans (by
    rw [abs_of_nonneg (by positivity), abs_one]
    exact add_le_add_left hu _)

end Asymptotics.ThinEdge
