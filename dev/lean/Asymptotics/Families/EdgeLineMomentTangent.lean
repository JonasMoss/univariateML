module

public import Asymptotics.Families.EdgeLineMomentFamilies
public import Asymptotics.Families.EdgeLineApprox

set_option linter.style.header false

/-! # The log-width coordinate of the moment tangent

At a hard edge, holding the mean fixes the product of broad width
and half-law mean. Holding the SD fixes the product of broad width
and the square root of the half-law variance. The log-width response
to a unit shape increment is therefore the negative logarithmic
derivative of the corresponding half-law quantity.

## Deviations

These are derivatives at finite shape. At a shape bound the chart
is differentiated on its smooth extension, with only inward steps
retained in the limit experiment.
-/

public section

open MeasureTheory Real
namespace Asymptotics.ThinEdge

variable {μ : ℝ → Measure ℝ} {v m : ℝ}

theorem LineChart.tangent_deriv {S : ℝ → ℝ → JointParam → Prop} {G : LinePoint → ℝ}
    (h : LineChart v S G) :
    HasDerivAt (fun u ↦ G ((0, 0), u)) (lineTangent v G 0) v := by
  have hp : HasDerivAt (fun u : ℝ ↦ (((0, 0), u) : LinePoint)) ((0, 0), 1) v :=
    (hasDerivAt_const v (0, 0)).prodMk (hasDerivAt_id' v)
  exact (h.2.1.differentiableAt (by norm_num)).hasFDerivAt.comp_hasDerivAt v hp

private theorem ratio_deriv {f : ℝ → ℝ} (hp : 0 < f v) (hc : ContDiffAt ℝ 2 f v) :
    HasDerivAt (fun u ↦ f v / f u) (-deriv f v / f v) v := by
  have hd := (hc.differentiableAt (by norm_num)).hasDerivAt
  apply ((hasDerivAt_const v (f v)).fun_div hd hp.ne').congr_deriv
  field_simp
  ring

theorem mean_line_tangent (hp : 0 < halfMean μ v) (hc : ContDiffAt ℝ 2 (halfMean μ) v) :
    lineTangent v (meanGraph μ v) 0 = -deriv (halfMean μ) v / halfMean μ v := by
  apply (mean_line_chart hp hc).tangent_deriv.unique
  simpa [meanGraph, meanWidth, hp.ne'] using (ratio_deriv hp hc).log (by simp [hp.ne'])

theorem sd_line_tangent (hv : m < v) (hp : 0 < halfVar μ v)
    (hc : ContDiffAt ℝ 2 (halfVar μ) v) (hj : ContDiffAt ℝ 2 (halfSecond μ) v) :
    lineTangent v (sdGraph μ v) 0 = -deriv (halfVar μ) v / (2 * halfVar μ v) := by
  apply (sd_line_chart hv hp hc hj).tangent_deriv.unique
  have h := ((ratio_deriv hp hc).sqrt (by simp [hp.ne'])).log (by simp [hp.ne'])
  rw [mul_comm 2, div_mul_eq_div_div]
  simpa [sdGraph, sdWidth, sdAdjust, hp.ne'] using h

theorem power_mean_line_tangent (hv : 0 < v) :
    lineTangent v (meanGraph powerHalf v) 0 =
      -deriv (halfMean powerHalf) v / halfMean powerHalf v :=
  mean_line_tangent (power_mean_pos hv) (power_halfMean_smooth hv)

theorem student_mean_line_tangent (hv : 1 < v) :
    lineTangent v (meanGraph studentHalf v) 0 =
      -deriv (halfMean studentHalf) v / halfMean studentHalf v :=
  mean_line_tangent (student_halfMean_pos hv) (student_halfMean_smooth hv)

theorem power_sd_line_tangent (hv : 0 < v) :
    lineTangent v (sdGraph powerHalf v) 0 =
      -deriv (halfVar powerHalf) v / (2 * halfVar powerHalf v) :=
  sd_line_tangent hv (power_variance_pos hv)
    ((power_halfSecond_smooth hv).sub ((power_halfMean_smooth hv).pow 2))
    (power_halfSecond_smooth hv)

theorem student_sd_line_tangent (hv : 2 < v) :
    lineTangent v (sdGraph studentHalf v) 0 =
      -deriv (halfVar studentHalf) v / (2 * halfVar studentHalf v) :=
  sd_line_tangent hv (student_variance_pos hv)
    ((student_halfSecond_smooth hv).sub ((student_halfMean_smooth (by linarith : 1 < v)).pow 2))
    (student_halfSecond_smooth hv)

end Asymptotics.ThinEdge
