module

public import Asymptotics.Families.ParetoShapeBasic
public import Asymptotics.Families.ParetoClanJointLocal
public import Asymptotics.Families.ParetoJointCurvature
import all Asymptotics.Edge.CurvatureSelection

set_option linter.style.header false

/-!
# Local selection for a Pareto threshold with free upper shape

When the lower exponent is at most two, the inverse-square pole controls
every direction that moves the threshold. In the pure upper-shape direction
the curvature is the negative of the corresponding information entry.
Above two, negative expected curvature follows for all directions from
the full information identity.

## Deviations

The coordinates are outward displacement and upper shape. The scale,
lower shape and power are held fixed. Agreement requires consistency
and feasibility of both the local fit and its competitor.
-/

public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open scoped Matrix InnerProductSpace

namespace Asymptotics.ParetoShapeGlobal

open EndpointCurvature OneSidedCurvature ParetoClanMoving ParetoClanJoint

open ParetoJointCurvature (add_localization)

local notation "Z" => ℝ × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

private noncomputable def curv (p : GB2.Parameter) (x : ℝ) (z w : Z) : ℝ :=
  paretoH (p 0) (p 1) (x + z.1) (p 3) z.2 w.1 0 w.2

private theorem curv_measurable (p : GB2.Parameter) (z w : Z) :
    Measurable (fun x ↦ curv p x z w) :=
  ParetoJointCurvature.curv_measurable .shape p z w

local notation "W" => EuclideanSpace ℝ (Fin 5)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private def direction (v : Z) : W := !₂[-v.1, 0, 0, v.2, 0]

private theorem direction_ne {v : Z} (hv : v ∈ Metric.sphere (0 : Z) 1) :
    direction v ≠ 0 := by
  intro h
  have h0 : -v.1 = 0 := congrArg (fun w : W ↦ w 0) h
  have h3 : v.2 = 0 := congrArg (fun w : W ↦ w 3) h
  have : v = 0 := Prod.ext (neg_eq_zero.mp h0) h3
  simp [this] at hv

private theorem curv_eval (p : GB2.Parameter) (y : ℝ) (v : Z) :
    curv p (0 + exp y) (0, p 2) v =
      ⟪direction v, upperHessian 0 y (report 0 p) (direction v)⟫_ℝ := by
  rw [PiLp.inner_apply, Fin.sum_univ_succ, Fin.sum_univ_four]
  simp only [hessian_row_zero, hessian_row_succ, obs_truth, report_tail,
    ratio_truth, ratio2_truth, Fin.sum_univ_four]
  simp [direction, curv, paretoH, normal, add_comm (p 2) (p 1), GB2.obsDerivative,
    GB2.hessianMatrix, obsScore,
    ParetoClanThreshold.k, exp_neg]
  ring

private theorem regular_negative (hp : p ∈ GB2.domain) (ha2 : 2 < p 0 * p 1)
    (v : Z) (hv : v ∈ Metric.sphere (0 : Z) 1) :
    (∫ x, curv p x (0, p 2) v ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0 := by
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

private theorem shape_negative (hp : p ∈ GB2.domain)
    {w : Z} (hw : w ∈ Metric.sphere (0 : Z) 1) (hzero : w.1 = 0)
    (_hi : Integrable (fun x ↦ curv p x (0, p 2) w) (law 0 (p 3) (p 0) (p 1) (p 2))) :
    (∫ x, curv p x (0, p 2) w ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0 := by
  let := GB2.law_isProbabilityMeasure hp
  have hw2 : w.2 ≠ 0 := by
    intro he
    have : w = 0 := Prod.ext hzero he
    simp [this] at hw
  have h : ∀ y : ℝ, curv p (0 + exp y) (0, p 2) w =
      GB2.hessianMatrix y p 2 2 * w.2 ^ 2 := by
    intro y
    simp [curv, paretoH, normal, hzero, GB2.hessianMatrix, add_comm (p 2) (p 1)]
  rw [law_eq_map, integral_map (by fun_prop) (curv_measurable p _ w).aestronglyMeasurable]
  simp_rw [h]
  rw [integral_mul_const]
  change (∫ y, GB2.hessianMatrix y p 2 2 ∂GB2.law p) * w.2 ^ 2 < 0
  rw [nuisance_entry_mean hp]
  exact mul_neg_of_neg_of_pos (neg_neg_of_pos (GB2.scoreMoments hp).posDef.diag_pos)
    (sq_pos_of_ne_zero hw2)

/-- Strict concavity on all feasible points in a fixed ball, simultaneously
for all sufficiently large sample sizes almost surely. -/
theorem strictConcave_event_all (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1)
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ
          (Metric.ball ((0, p 2) : Z) r ∩ {z | ∀ i : Fin n, 0 < s.obs i ω + z.1})
          (outward p (fun i : Fin n ↦ s.obs i ω)) :=
  ParetoJointCurvature.strictConcave_of_test .shape hp ha (regular_negative hp)
    (shape_negative hp) s

/-- A consistent feasible local maximum agrees with any consistent
feasible competitor with at least as large a likelihood. -/
theorem outward_agreement (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1) (_ha2 : p 0 * p 1 ≤ 2)
    (sample : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2)))
    {x y : ℕ → Ω → Z} (hx : Consistent P x (0, p 2)) (hy : Consistent P y (0, p 2))
    (hl : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + (x n ω).1) ∧
      IsLocalMax (outward p (fun i : Fin n ↦ sample.obs i ω)) (x n ω))}) atTop (𝓝 0))
    (hg : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + (y n ω).1) ∧
      outward p (fun i : Fin n ↦ sample.obs i ω) (x n ω) ≤
        outward p (fun i : Fin n ↦ sample.obs i ω) (y n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0) := by
  obtain ⟨r,hr,G,hG,_,hc⟩ := strictConcave_event_all hp ha sample
  refine OneSidedCurvature.agreement hG hc (add_localization hx hr hl ?_)
    (add_localization hy hr hg ?_)
  · exact fun _ _ hb hw ↦ ⟨⟨hb,hw.1⟩,hw.2.isLocalMaxOn _⟩
  · exact fun _ _ hb hw ↦ ⟨⟨hb,hw.1⟩,hw.2⟩

end Asymptotics.ParetoShapeGlobal
end
