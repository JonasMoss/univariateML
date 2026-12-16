module

public import Asymptotics.Families.EdgeLineLaw
public import Asymptotics.Families.EdgeLineLocal
public import Asymptotics.Families.EdgeLineCurve
public import Asymptotics.Families.EdgeLineSelection
public import Asymptotics.Families.EdgeLineFlat
public import Asymptotics.Families.EdgeLineSlope
public import Asymptotics.Families.EdgeLineExist
public import Asymptotics.Families.EdgeLineMomentTangent

set_option linter.style.header false

/-! # Half GED and Student fits with one moment held

Each family has a global estimator theorem for every smooth local graph
through truth. The exact mean and SD equations provide four applications.

## Deviations

The samples use oriented units. Shape starts at one for GED and two for
Student. Finite held SD excludes Student df two, even for competitors.
The existence result permits a selector localized at the fixed truth.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {v : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}

theorem power_line_fit_limit (hv : 1 ≤ v)
    (s : IIDSample P (powerHalf v)) (hg : LineChart v S G) :
    let μ := powerHalf v
    let g := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    LineFitLaw s (power (powerScale v)) (fun u ↦ log (powerScale u)) powPhi v
      (powerScale v) 1 S (lineTangent v G) (scoreCovariance μ g) := by
  have hp := one_pos.trans_le hv
  have h := power_family hp
  have hL : ∀ u, 0 < u → ∀ y, power (powerScale v) u (powerScale v * y) = powPhi u y := by
    intro u _ y
    rw [power, powPhi, mul_div_cancel_left₀ _ (powerScale_pos hp).ne']
  exact h.line_fit_law s hv hg (power_free_consistent hv s)
    power_log_cont power_smooth.cont (power_gain_meas _) (power_joint_expansion hp s)
    (power_joint_moments hp) (h.line_selection s hg (power_loss hp (powerScale_pos hp)).pos
      (fun _ hρ ↦ power_join_uniform hp hρ)
      (power_line_join_slope hp s) (power_line_scale_flat hp s))
    (power_winner hp) (hg.winner_curve hp h.peak hL s
      ((power_regular hp).line_objective_curve h.peak hg s (power_weight_tight hv s)))
    (power_line_exists hv s hg)

theorem power_mean_line_fit_limit (hv : 1 ≤ v) (s : IIDSample P (powerHalf v)) :
    let μ := powerHalf v
    let g := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    LineFitLaw s (power (powerScale v)) (fun u ↦ log (powerScale u)) powPhi v
      (powerScale v) 1 (lineMean powerHalf v)
      (lineTangent v (meanGraph powerHalf v)) (scoreCovariance μ g) :=
  power_line_fit_limit hv s (power_mean_line_chart (zero_lt_one.trans_le hv))

theorem power_sd_line_fit_limit (hv : 1 ≤ v) (s : IIDSample P (powerHalf v)) :
    let μ := powerHalf v
    let g := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    LineFitLaw s (power (powerScale v)) (fun u ↦ log (powerScale u)) powPhi v
      (powerScale v) 1 (lineSD powerHalf 0 v)
      (lineTangent v (sdGraph powerHalf v)) (scoreCovariance μ g) :=
  power_line_fit_limit hv s (power_sd_line_chart (zero_lt_one.trans_le hv))

theorem student_line_fit_limit (hv : 2 ≤ v)
    (s : IIDSample P (studentHalf v)) (hg : LineChart v S G) :
    let μ := studentHalf v
    let g := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    LineFitLaw s (student (studentScale v)) (fun u ↦ log (studentScale u)) stuPhi v
      (studentScale v) 2 S (lineTangent v G) (scoreCovariance μ g) := by
  have hp := two_pos.trans_le hv
  have h := student_family hp
  have hL : ∀ u, 0 < u → ∀ y, student (studentScale v) u (studentScale v * y) = stuPhi u y := by
    intro u _ y
    rw [student, stuPhi, mul_div_cancel_left₀ _ (studentScale_pos hp).ne']
  exact h.line_fit_law s hv hg (student_free_consistent hv s)
    student_log_cont student_smooth.cont (student_gain_meas _) (student_joint_expansion hp s)
    (student_joint_moments hp) (h.line_selection s hg (student_loss hp (studentScale_pos hp)).pos
      (fun _ hρ ↦ student_join_uniform hp hρ)
      (student_line_join_slope hp s) (student_line_scale_flat hp s))
    (student_winner hp) (hg.winner_curve hp h.peak hL s
      ((student_regular hp).line_objective_curve h.peak hg s (student_weight_tight hv s)))
    (student_line_exists hv s hg)

theorem student_mean_line_fit_limit (hv : 2 ≤ v) (s : IIDSample P (studentHalf v)) :
    let μ := studentHalf v
    let g := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    LineFitLaw s (student (studentScale v)) (fun u ↦ log (studentScale u)) stuPhi v
      (studentScale v) 2 (lineMean studentHalf v)
      (lineTangent v (meanGraph studentHalf v)) (scoreCovariance μ g) :=
  student_line_fit_limit hv s (student_mean_line_chart (one_lt_two.trans_le hv))

theorem student_sd_line_fit_limit (hv : 2 < v) (s : IIDSample P (studentHalf v)) :
    let μ := studentHalf v
    let g := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    LineFitLaw s (student (studentScale v)) (fun u ↦ log (studentScale u)) stuPhi v
      (studentScale v) 2 (lineSD studentHalf 2 v)
      (lineTangent v (sdGraph studentHalf v)) (scoreCovariance μ g) :=
  student_line_fit_limit hv.le s (student_sd_line_chart hv)

end Asymptotics.ThinEdge
