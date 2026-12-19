module

public import Asymptotics.Families.EdgeLineMoment
public import Asymptotics.Families.EdgeSDVariance
import Asymptotics.Families.BroadSmooth
import all Asymptotics.Families.TrGammaLocal

set_option linter.style.header false

/-! # Smooth mean and SD restrictions for the GED and Student half laws

The first two raw moments are smooth wherever finite. The GED formulas
use Gamma at positive arguments. The Student mean uses the ordinary
Student width and stays smooth across two degrees of freedom, even
though the variance diverges there.

## Deviations

The results are local at finite shape. The Student SD chart requires
more than two degrees of freedom. The mean chart alone extends down
to every shape strictly above one.
-/

public section

open Real Filter Topology
namespace Asymptotics.ThinEdge

variable {v : ℝ}

private theorem power_raw_smooth (hv : 0 < v) {a : ℝ} (ha : 0 < a) :
    ContDiffAt ℝ 2 (fun u ↦ powerScale u * (1 / u * Gamma (a / u))) v := by
  have hs : ContDiffAt ℝ 2 powerScale v := by
    apply (power_log_smooth hv).exp.congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds hv] with u hu
    exact (exp_log (powerScale_pos hu)).symm
  have hg : ContDiffAt ℝ 2 Gamma (a / v) :=
    (Special.analyticAt_Gamma (div_pos ha hv)).contDiffAt
  have hc : ContDiffAt ℝ 2 (fun u : ℝ ↦ Gamma (a / u)) v :=
    hg.comp v (f := fun u ↦ a / u) (by fun_prop (disch := exact hv.ne'))
  exact hs.mul (ContDiffAt.mul (by fun_prop (disch := exact hv.ne')) hc)

theorem power_halfMean_smooth (hv : 0 < v) :
    ContDiffAt ℝ 2 (halfMean powerHalf) v := by
  apply (power_raw_smooth hv (by norm_num : (0 : ℝ) < 2)).congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hv] with u hu
  exact power_mean hu

theorem power_halfSecond_smooth (hv : 0 < v) :
    ContDiffAt ℝ 2 (halfSecond powerHalf) v := by
  apply (power_raw_smooth hv (by norm_num : (0 : ℝ) < 3)).congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hv] with u hu
  exact power_second hu

theorem student_halfMean_pos (hv : 1 < v) : 0 < halfMean studentHalf v := by
  change 0 < ∫ x, x ∂halfLaw (student (studentScale v) v) (studentScale v)
  rw [student_mean hv]
  have hp := zero_lt_one.trans hv
  exact div_pos (mul_pos (studentScale_pos hp) hp) (sub_pos.mpr hv)

theorem student_halfMean_smooth (hv : 1 < v) :
    ContDiffAt ℝ 2 (halfMean studentHalf) v := by
  have hs : ContDiffAt ℝ 2 studentScale v := by
    apply (student_log_smooth (zero_lt_one.trans hv)).exp.congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds (zero_lt_one.trans hv)] with u hu
    exact (exp_log (studentScale_pos hu)).symm
  have hc : ContDiffAt ℝ 2 (fun u ↦ studentScale u * u / (u - 1)) v :=
    (hs.mul contDiffAt_id).div (by fun_prop) (sub_pos.mpr hv).ne'
  apply hc.congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hv] with u hu
  exact student_mean hu

theorem student_halfSecond_smooth (hv : 2 < v) :
    ContDiffAt ℝ 2 (halfSecond studentHalf) v := by
  have hc : ContDiffAt ℝ 2 (fun u : ℝ ↦ u / (u - 2)) v := by
    fun_prop (disch := exact (sub_pos.mpr hv).ne')
  apply hc.congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hv] with u hu
  exact student_second hu

theorem power_mean_line_chart (hv : 0 < v) :
    LineChart v (lineMean powerHalf v) (meanGraph powerHalf v) :=
  mean_line_chart (power_mean_pos hv) (power_halfMean_smooth hv)

theorem student_mean_line_chart (hv : 1 < v) :
    LineChart v (lineMean studentHalf v) (meanGraph studentHalf v) :=
  mean_line_chart (student_halfMean_pos hv) (student_halfMean_smooth hv)

theorem power_sd_line_chart (hv : 0 < v) :
    LineChart v (lineSD powerHalf 0 v) (sdGraph powerHalf v) :=
  sd_line_chart hv (power_variance_pos hv)
    ((power_halfSecond_smooth hv).sub ((power_halfMean_smooth hv).pow 2))
    (power_halfSecond_smooth hv)

theorem student_sd_line_chart (hv : 2 < v) :
    LineChart v (lineSD studentHalf 2 v) (sdGraph studentHalf v) :=
  sd_line_chart hv (student_variance_pos hv)
    ((student_halfSecond_smooth hv).sub ((student_halfMean_smooth (by linarith : 1 < v)).pow 2))
    (student_halfSecond_smooth hv)

end Asymptotics.ThinEdge
