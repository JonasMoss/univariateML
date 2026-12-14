module

public import Asymptotics.Families.ParetoClanJointLocal

set_option linter.style.header false

/-!
# Scale variance when the threshold is estimated at a faster rate

A pointwise quadratic identity relates the scale score and the scale
Hessian. Centering and the information identity then determine the
information without evaluating a beta integral.

## Deviations

This computes the information for physical scale with all other
coordinates held. In the joint regular regime one must invert the
entire free block before taking the scale entry.
-/

public section

open MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2

private theorem scale_identity (p : Parameter) (y : ℝ) :
    (p 1 + p 2) * hessianMatrix y p 3 3 =
      score y p 3 * score y p 3 -
        (p 1 + p 2 + p 0 * (p 2 - p 1)) / p 3 * score y p 3 -
        p 0 ^ 2 * p 1 * p 2 / p 3 ^ 2 := by
  simp [hessianMatrix, score]
  ring

theorem scale_information {p : Parameter} (hp : p ∈ domain) :
    information p 3 3 = p 0 ^ 2 * p 1 * p 2 / ((p 1 + p 2 + 1) * p 3 ^ 2) := by
  let := law_isProbabilityMeasure hp
  have hi : MemLp (fun y ↦ score y p 3) 2 (law p) :=
    LocalDensity.score_memLp regularDensity hp 3
  have he : (∫ y, score y p 3 ∂law p) = 0 :=
    LocalDensity.score_coord_mean regularDensity hp 3
  have hsq : (∫ y, score y p 3 * score y p 3 ∂law p) = information p 3 3 := by
    change _ = cov[fun y ↦ score y p 3, fun y ↦ score y p 3; law p]
    rw [covariance_eq_sub hi hi, he, zero_mul, sub_zero]
    rfl
  have h := integral_congr_ae (ae_of_all (law p) (scale_identity p))
  let c := (p 1 + p 2 + p 0 * (p 2 - p 1)) / p 3
  have h1 : Integrable (fun y ↦ score y p 3 * score y p 3) (law p) :=
    hi.integrable_mul hi
  have h2 := (hi.integrable (by norm_num)).const_mul c
  have h12 : Integrable (fun y ↦ score y p 3 * score y p 3 - c * score y p 3) (law p) := h1.sub h2
  rw [integral_const_mul, ParetoClanJoint.nuisance_entry_mean hp,
    integral_sub h12 (integrable_const _), integral_sub h1 h2,
    integral_const_mul, he, mul_zero, sub_zero, hsq, integral_const,
    probReal_univ, one_smul] at h
  have hpos : 0 < p 1 + p 2 + 1 := by positivity [hp.2.1, hp.2.2.1]
  rw [mul_comm (p 1 + p 2 + 1), ← div_div, eq_div_iff hpos.ne']
  linarith only [h]

end Asymptotics.GB2
end
