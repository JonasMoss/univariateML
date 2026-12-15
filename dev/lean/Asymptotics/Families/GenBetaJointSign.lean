module

public import Asymptotics.Families.GenBetaMovingLocal
public import Asymptotics.Edge.EndpointCurvature

set_option linter.style.header false

/-!
# Mean curvature for a moving beta endpoint with free nuisance parameters

At truth, the directional second derivative in the negative log endpoint,
power and opposite shape is the restriction of the joint log Hessian.
In directions fixing the endpoint only the nuisance information is needed.

## Deviations

The moving edge shape is held above one. The full joint information
argument assumes that shape exceeds two. At and below two this file
treats only directions fixing the endpoint.
-/

public section

open Filter Topology MeasureTheory Real RealInnerProductSpace
open scoped Matrix InnerProductSpace

namespace Asymptotics.GenBetaJointSign

open GenBetaPowerLocal GenBetaMoving EndpointCurvature

local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {p : V}

private def direction (v : V) : W := !₂[v 0, v 1, v 2, 0]

private theorem direction_ne {v : V} (hv : v ∈ Metric.sphere (0 : V) 1) :
    direction v ≠ 0 := by
  intro h
  have h0 : v 0 = 0 := congrArg (fun w : W ↦ w 0) h
  have h1 : v 1 = 0 := congrArg (fun w : W ↦ w 1) h
  have h2 : v 2 = 0 := congrArg (fun w : W ↦ w 2) h
  have : v = 0 := by ext i; fin_cases i <;> assumption
  simp [this] at hv

private theorem measurable_betaH (p v : V) :
    Measurable (fun x ↦ betaH (p 2) x (p 0) (p 1) (-(v 0)) (v 1) (v 2)) := by
  unfold betaH
  fun_prop

private theorem kumar_aux {a : ℝ} (ha : 0 < a) (y : ℝ) :
    Kumar.r a y = exp y / (exp (a * exp y) - 1) ∧
    Kumar.h a y = (exp y)^2 * exp (a * exp y) / (exp (a * exp y) - 1)^2 := by
  have hb : 0 < exp (a * exp y) - 1 := sub_pos.mpr
    (one_lt_exp_iff.mpr (mul_pos ha (exp_pos y)))
  have he : Kumar.base a y = (exp (a * exp y) - 1) / exp (a * exp y) := by
    rw [Kumar.base, exp_neg]
    field_simp
  rw [Kumar.r, Kumar.h, he, exp_neg]
  constructor <;> field_simp

private theorem curv_eval (hp : p ∈ positiveDomain) (y : ℝ) (v : V) :
    betaH (p 2) (0 + exp y) (p 0) (p 1) (-(v 0)) (v 1) (v 2) =
      ⟪direction v, upperHessian 0 y (report 0 p) (direction v)⟫_ℝ := by
  rw [PiLp.inner_apply, Fin.sum_univ_succ, Fin.sum_univ_three]
  simp only [hessian_row_zero, hessian_row_succ, obs_truth, report_tail,
    ratio_truth, ratio2_truth, Fin.sum_univ_three]
  obtain ⟨hr, hh⟩ := kumar_aux hp.1 y
  have ha := hp.1
  have hb : 0 < exp (p 0 * exp y) - 1 := sub_pos.mpr
    (one_lt_exp_iff.mpr (mul_pos ha (exp_pos y)))
  simp [direction, betaH, normal, obsDerivative, obsSecond, hessianMatrix, obsScore,
    hr, hh, exp_neg]
  field_simp
  ring

theorem regular_negative (hp : p ∈ positiveDomain) (hq : 2 < p 2)
    (v : V) (hv : v ∈ Metric.sphere (0 : V) 1) :
    (∫ x, betaH (p 2) x (p 0) (p 1) (-(v 0)) (v 1) (v 2) ∂physicalLaw 0 p) < 0 := by
  let w := direction v
  let ev : (W →L[ℝ] W) →L[ℝ] ℝ :=
    (innerSL ℝ w).comp (ContinuousLinearMap.apply ℝ W w)
  have hpos : 0 < ⟪w, op (jointInformation p) w⟫_ℝ := by
    rw [Matrix.inner_toEuclideanCLM]
    simpa using (GenBetaMoving.information_posDef hp hq).dotProduct_mulVec_pos
      (show WithLp.ofLp w ≠ 0 from fun h ↦ direction_ne hv (WithLp.ofLp_injective 2 h))
  rw [physicalLaw_map, integral_map (by fun_prop) (measurable_betaH p v).aestronglyMeasurable]
  simp_rw [curv_eval hp]
  change (∫ y, ev (upperHessian 0 y (report 0 p)) ∂law p) < 0
  rw [ev.integral_comp_comm (localData hp hq 0).integrable_hessian,
    upperMeanHessian hp hq, map_neg]
  exact neg_neg_of_pos hpos

private def nuisance (v : V) : V := !₂[v 1, v 2, 0]

private theorem pure_eval (hp : p ∈ positiveDomain) (y : ℝ) (v : V) (hzero : v 0 = 0) :
    betaH (p 2) (0 + exp y) (p 0) (p 1) (-(v 0)) (v 1) (v 2) =
      ⟪nuisance v, hessian y p (nuisance v)⟫_ℝ := by
  rw [hessian, Matrix.inner_toEuclideanCLM]
  simp [nuisance, Matrix.mulVec, dotProduct, Fin.sum_univ_three, betaH, normal, hzero,
    hessianMatrix, (kumar_aux hp.1 y).2, div_pow]
  ring

theorem pure_negative (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (v : V) (hv : v ∈ Metric.sphere (0 : V) 1) (hzero : v 0 = 0) :
    (∫ x, betaH (p 2) x (p 0) (p 1) (-(v 0)) (v 1) (v 2) ∂physicalLaw 0 p) < 0 := by
  have hd : p ∈ GenBetaPowerLocal.domain := ⟨hp, hq.ne'⟩
  let w := nuisance v
  have hw : w ≠ 0 := by
    intro h
    have h1 : v 1 = 0 := congrArg (fun u : V ↦ u 0) h
    have h2 : v 2 = 0 := congrArg (fun u : V ↦ u 1) h
    have : v = 0 := by ext i; fin_cases i <;> assumption
    simp [this] at hv
  let ev : (V →L[ℝ] V) →L[ℝ] ℝ :=
    (innerSL ℝ w).comp (ContinuousLinearMap.apply ℝ V w)
  have hpos : 0 < ⟪w, op (information p) w⟫_ℝ := by
    rw [Matrix.inner_toEuclideanCLM]
    simpa using (scoreMoments hd).posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp w ≠ 0 from fun h ↦ hw (WithLp.ofLp_injective 2 h))
  rw [physicalLaw_map, integral_map (by fun_prop) (measurable_betaH p v).aestronglyMeasurable]
  simp_rw [fun y ↦ pure_eval hp y v hzero]
  change (∫ y, ev (hessian y p) ∂law p) < 0
  rw [ev.integral_comp_comm (LocalDensity.hessian_integrable regularDensity hd),
    mean_hessian hd, map_neg]
  exact neg_neg_of_pos hpos

end Asymptotics.GenBetaJointSign
end
