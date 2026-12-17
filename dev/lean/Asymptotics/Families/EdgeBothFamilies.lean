module

public import Asymptotics.Families.EdgeBothLaw
public import Asymptotics.Families.EdgeBothFlatFamilies
public import Asymptotics.Families.EdgeBothSelection
public import Asymptotics.Families.EdgeBothChart
public import Asymptotics.Families.EdgeBothExist

set_option linter.style.header false

/-! # Half GED and Student with mean and SD held

The joint Poisson law determines the fitted join, both widths, shape,
zero-width flag, sample minimum and maximized gain.

## Deviations

The theorem uses oriented half laws at finite interior shape. The GED
boundary at shape one has a separate second-order law.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {v : ℝ}

theorem power_both_fit_limit (hv : 1 < v) (s : IIDSample P (powerHalf v)) :
    BothFitLaw s (power (powerScale v)) (fun u ↦ log (powerScale u)) powPhi v
      (powerScale v) 1 (bothSet powerHalf 0 v) := by
  have hp := one_pos.trans hv
  have h := power_family hp
  obtain ⟨G, hg⟩ := power_both_chart hp
  exact h.both_fit_law s hv hg (power_free_consistent hv.le s)
    power_log_cont power_smooth.cont (power_gain_meas _) (power_joint_expansion hp s)
    (power_joint_moments hp) (h.both_selection s hv hg (power_loss hp (powerScale_pos hp)).pos
      (fun _ hρ ↦ power_join_uniform hp hρ)
      (power_line_join_slope hp s) (power_both_flat hv.le s))
    (power_winner hp) (power_both_exists hv.le s hg)

theorem student_both_fit_limit (hv : 2 < v) (s : IIDSample P (studentHalf v)) :
    BothFitLaw s (student (studentScale v)) (fun u ↦ log (studentScale u)) stuPhi v
      (studentScale v) 2 (bothSet studentHalf 2 v) := by
  have hp := two_pos.trans hv
  have h := student_family hp
  obtain ⟨G, hg⟩ := student_both_chart hv
  exact h.both_fit_law s hv hg (student_free_consistent hv.le s)
    student_log_cont student_smooth.cont (student_gain_meas _) (student_joint_expansion hp s)
    (student_joint_moments hp) (h.both_selection s hv hg (student_loss hp (studentScale_pos hp)).pos
      (fun _ hρ ↦ student_join_uniform hp hρ)
      (student_line_join_slope hp s) (student_both_flat hv.le s))
    (student_winner hp) (student_both_exists hv.le s hg)

end Asymptotics.ThinEdge
