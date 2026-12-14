module

public import Asymptotics.Families.ParetoScaleCurvature
public import Asymptotics.Families.ParetoClanJointLocal
import all Asymptotics.Families.ParetoScaleCurvature

set_option linter.style.header false

/-!
# Common Pareto strict concavity event above exponent one

At lower exponents above two the directional test is obtained from the full
Feller–Pareto Hessian by reversing the threshold coordinate and holding all
shapes. The same local strict concavity conclusion then applies across all
three rates.

## Deviations

The argument fixes the shapes and varies only physical scale and threshold.
The neighborhood depends on the truth. Global localization is separate.
-/

public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open scoped Matrix InnerProductSpace

namespace Asymptotics.ParetoScaleGlobal

open EndpointCurvature ParetoClanMoving ParetoClanJoint

local notation "Z" => ℝ × ℝ
local notation "W" => EuclideanSpace ℝ (Fin 5)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

private def direction (v : Z) : W := !₂[-v.1, 0, 0, 0, v.2]

private theorem direction_ne {v : Z} (hv : v ∈ Metric.sphere (0 : Z) 1) :
    direction v ≠ 0 := by
  intro h
  have h0 : -v.1 = 0 := congrArg (fun w : W ↦ w 0) h
  have h4 : v.2 = 0 := congrArg (fun w : W ↦ w 4) h
  have : v = 0 := Prod.ext (neg_eq_zero.mp h0) h4
  simp [this] at hv

private theorem curv_eval (p : GB2.Parameter) (y : ℝ) (v : Z) :
    curv p (0 + exp y) (0, p 3) v =
      ⟪direction v, upperHessian 0 y (report 0 p) (direction v)⟫_ℝ := by
  rw [PiLp.inner_apply, Fin.sum_univ_succ, Fin.sum_univ_four]
  simp only [hessian_row_zero, hessian_row_succ, obs_truth, report_tail,
    ratio_truth, ratio2_truth, Fin.sum_univ_four]
  simp [direction, curv, paretoH, GB2.obsDerivative, GB2.hessianMatrix, obsScore,
    ParetoClanThreshold.k, exp_neg]
  ring

private theorem regular_negative (hp : p ∈ GB2.domain) (ha2 : 2 < p 0 * p 1)
    (v : Z) (hv : v ∈ Metric.sphere (0 : Z) 1) :
    (∫ x, curv p x (0, p 3) v ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0 := by
  let w := direction v
  let ev : (W →L[ℝ] W) →L[ℝ] ℝ :=
    (innerSL ℝ w).comp (ContinuousLinearMap.apply ℝ W w)
  have hpos : 0 < ⟪w, op (information p) w⟫_ℝ := by
    rw [Matrix.inner_toEuclideanCLM]
    simpa using (information_posDef hp ha2).dotProduct_mulVec_pos
      (show WithLp.ofLp w ≠ 0 from fun h ↦ direction_ne hv (WithLp.ofLp_injective 2 h))
  rw [law_eq_map, integral_map (by fun_prop) (curv_measurable p _ v).aestronglyMeasurable]
  simp_rw [curv_eval]
  change (∫ y, ev (upperHessian 0 y (report 0 p)) ∂GB2.law p) < 0
  rw [ev.integral_comp_comm (localData hp ha2 0).integrable_hessian,
    upperMeanHessian hp ha2, map_neg]
  exact neg_neg_of_pos hpos

/-- Strict concavity on all feasible points in a fixed ball, simultaneously
for all sufficiently large sample sizes almost surely. -/
theorem strictConcave_event_all (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1)
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ
          (Metric.ball ((0, p 3) : Z) r ∩ {z | ∀ i : Fin n, 0 < s.obs i ω + z.1})
          (outward p (fun i : Fin n ↦ s.obs i ω)) := by
  exact strictConcave_of_test hp ha (regular_negative hp) s

end Asymptotics.ParetoScaleGlobal
end
