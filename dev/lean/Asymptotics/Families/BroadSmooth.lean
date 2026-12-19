module

public import Asymptotics.Families.BroadInformation
import all Asymptotics.Families.TrGammaLocal
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Shape smoothness of the half-law log normalizers

Both log normalizers are twice continuously differentiable at every
positive shape, by analyticity of Gamma on the positive half-line.

## Deviations

This is a local assertion at positive shape. There is no extension
through zero or the infinite-shape limit.
-/

public section

open Real
namespace Asymptotics.ThinEdge

variable {v : ℝ}

theorem power_log_smooth (hv : 0 < v) :
    ContDiffAt ℝ 2 (fun u ↦ log (powerScale u)) v := by
  have hi : ContDiffAt ℝ 2 (fun u : ℝ ↦ 1 + 1 / u) v := by
    fun_prop (disch := exact hv.ne')
  have hg : ContDiffAt ℝ 2 Gamma (1 + 1 / v) :=
    (Special.analyticAt_Gamma (by positivity)).contDiffAt
  have h : ContDiffAt ℝ 2 (fun u : ℝ ↦ Gamma (1 + 1 / u)) v :=
    hg.comp v (f := fun u ↦ 1 + 1 / u) hi
  exact (h.inv (Gamma_pos_of_pos (by positivity)).ne').log (powerScale_pos hv).ne'

theorem student_log_smooth (hv : 0 < v) :
    ContDiffAt ℝ 2 (fun u ↦ log (studentScale u)) v := by
  have hg (x : ℝ) (hx : 0 < x) : ContDiffAt ℝ 2 Gamma x :=
    (Special.analyticAt_Gamma hx).contDiffAt
  have hn : ContDiffAt ℝ 2 (fun u : ℝ ↦ Gamma ((u + 1) / 2)) v :=
    (hg _ (by positivity)).comp v (f := fun u ↦ (u + 1) / 2) (by fun_prop)
  have hd : ContDiffAt ℝ 2 (fun u : ℝ ↦ Gamma (u / 2)) v :=
    (hg _ (by positivity)).comp v (f := fun u ↦ u / 2) (by fun_prop)
  have hs : ContDiffAt ℝ 2 (fun u : ℝ ↦ sqrt (π * u)) v := by
    fun_prop (disch := positivity)
  exact ((contDiffAt_const.mul hn).div (hs.mul hd)
    (mul_ne_zero (sqrt_pos.mpr (by positivity)).ne' (Gamma_pos_of_pos (by positivity)).ne')).log
      (studentScale_pos hv).ne'

end Asymptotics.ThinEdge
