module

public import Asymptotics.Basic.ScalarScore
public import Asymptotics.Families.BroadExpansion
public import Asymptotics.Families.BroadPowerScale
public import Asymptotics.Families.BroadStudentScale
public import Asymptotics.Families.BroadStudent

set_option linter.style.header false

/-! # Broad log likelihood for half GED and half Student

The score moments here have the input type of the joint marked Poisson
and Gaussian limit. The variance equals the quadratic coefficient in
each log-scale expansion.

## Deviations

The join term allows varying shape throughout the positive half-line.
The unshifted term and its score concern held shape, with unit true
scale. These are local likelihood results before applying any holds
on reported means or standard deviations.
-/

public section

open Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {v : ℝ}

theorem power_shift (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    ShiftExpansion s powPhi v (powerScale v) := by
  refine shift_expansion s hv power_smooth (power_bound hv) ?_
  refine spatial_mean (φ := powPhi v) (powerScale_pos hv)
    (power_density (powerScale_pos hv) v) (zero_rpow hv.ne') (tendsto_rpow_atTop hv)
    (continuous_rpow_const hv.le) (power_smooth.deriv v hv) ?_
  intro x hx
  unfold powGrad
  positivity

theorem student_shift (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    ShiftExpansion s stuPhi v (studentScale v) := by
  refine shift_expansion s hv student_smooth (student_bound hv) ?_
  refine spatial_mean (φ := stuPhi v) (studentScale_pos hv)
    (student_density (studentScale_pos hv) v) ?_ ?_ ?_ (student_smooth.deriv v hv) ?_
  · simp [stuPhi]
  · unfold stuPhi
    simpa using student_top hv one_pos
  · unfold stuPhi
    fun_prop (disch := intros; positivity)
  · intro x hx
    unfold stuGrad
    positivity

theorem power_broad (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    BroadExpansion s (powPhi v) (fun x ↦ powScore v x 0) (powerScale v) v :=
  broad_expansion s (power_shift hv s) (power_scale hv)

theorem student_broad (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    BroadExpansion s (stuPhi v) (fun x ↦ stuScore v x 0) (studentScale v) (2 * v / (v + 3)) := by
  rw [← stuInfo_eq hv]
  exact broad_expansion s (student_shift hv s) (student_scale hv)

theorem power_moments (hv : 0 < v) :
    ScoreMoments (halfLaw (power (powerScale v) v) (powerScale v))
      (scalarScore fun x ↦ powScore v x 0) (scalarInfo v) := by
  let _ := power_probability hv
  exact ScoreMoments.of_scalar hv (power_score_moments hv)

theorem student_moments (hv : 0 < v) :
    ScoreMoments (halfLaw (student (studentScale v) v) (studentScale v))
      (scalarScore fun x ↦ stuScore v x 0) (scalarInfo (2 * v / (v + 3))) := by
  let _ := student_probability hv
  exact ScoreMoments.of_scalar (by positivity) (student_score_moments hv)

end Asymptotics.ThinEdge
