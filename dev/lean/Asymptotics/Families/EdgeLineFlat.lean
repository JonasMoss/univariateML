module

public import Asymptotics.Families.EdgeLineScore
public import Asymptotics.Families.BroadFamilies
import all Asymptotics.Families.EdgeMomentFlat

set_option linter.style.header false

/-! # Small scale slopes at nearby shapes for the two half laws

The GED scale score with varying shape is controlled by one extra
power of the sample value. The Student bound is constant on the
whole shape interval.

## Deviations

These bounds concern the clipped broad term only. They apply at a
fixed positive shape, including Student laws of infinite variance.
-/

public section

open MeasureTheory Real Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {v : ℝ}

theorem power_line_scale_flat (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    LineScaleFlat s powPhi v := by
  let _ := power_probability hv
  have hi := power_moment_integrable hv (by linarith : -1 < v + 1)
  refine lineScaleFlat_of_score (S := powScore) s hv
    (fun u hu ↦ continuous_rpow_const hu.le) (fun u hu ↦ (power_scale hu).score)
    ?_ (fun u hu r ↦ by simp [powScore, zero_rpow hu.ne']) (power_score_moments hv).2.1
    (H := fun x ↦ (v + 1) * (1 + 2 ^ (v + 1) * (1 + |x ^ (v + 1)|)) * exp (v + 1) + 1) ?_ ?_
  · intro t ht
    unfold powScore
    refine ContinuousAt.sub (ContinuousAt.mul (ContinuousAt.mul (by fun_prop) ?_)
      (by fun_prop)) continuousAt_const
    exact ContinuousAt.rpow (by fun_prop) (by fun_prop) (Or.inr ht)
  · have h := ((integrable_const 1).add hi.abs).const_mul (2 ^ (v + 1))
    exact (((integrable_const 1).add h).const_mul _ |>.mul_const _).add (integrable_const 1)
  intro u hu x d r hd hr
  have hp := (half_pos hv).trans_le hu.1
  let y := max (x - d) 0
  have hy : 0 ≤ y := le_max_right ..
  have hb : y ^ u ≤ 1 + 2 ^ (v + 1) * (1 + |x ^ (v + 1)|) := by
    rcases le_total y 1 with h | h
    · exact (rpow_le_one hy h hp.le).trans (le_add_of_nonneg_right (by positivity))
    exact (rpow_le_rpow_of_exponent_le h hu.2).trans
      ((clipped_power (by positivity : 0 < v + 1) x d hd).trans (le_add_of_nonneg_left zero_le_one))
  have he : exp (-u * r) ≤ exp (v + 1) :=
    exp_le_exp.mpr (by nlinarith [(abs_le.mp hr).1, hu.2])
  rw [powScore]
  refine (abs_sub _ _).trans ?_
  rw [abs_of_nonneg (by positivity : 0 ≤ u * y ^ u * exp (-u * r)), abs_one]
  exact add_le_add_left (mul_le_mul (mul_le_mul hu.2 hb (by positivity) (by positivity))
    he (exp_pos _).le (by positivity)) _

theorem student_line_scale_flat (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    LineScaleFlat s stuPhi v := by
  let _ := student_probability hv
  refine lineScaleFlat_of_score (S := stuScore) s hv
    (fun u hu ↦ by unfold stuPhi; fun_prop (disch := intros; positivity))
    (fun u hu ↦ (student_scale hu).score) ?_ (fun _ _ r ↦ by simp [stuScore])
    (student_score_moments hv).2.1 (integrable_const (v + 1 + 1 + 1)) ?_
  · intro t ht
    unfold stuScore
    fun_prop (disch := positivity)
  intro u hu x d r _ _
  have hp := (half_pos hv).trans_le hu.1
  let y := max (x - d) 0
  have hb : (u + 1) * y ^ 2 / (u * exp r ^ 2 + y ^ 2) ≤ u + 1 :=
    (div_le_iff₀ (by positivity)).mpr
      (mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (by positivity)) (by positivity))
  exact (abs_sub _ _).trans (by
    rw [abs_of_nonneg (by positivity), abs_one]
    exact add_le_add_left (hb.trans (add_le_add_left hu.2 _)) _)

end Asymptotics.ThinEdge
