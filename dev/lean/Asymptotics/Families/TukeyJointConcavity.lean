module

public import Asymptotics.Families.TukeyJointChart
public import Asymptotics.Edge.AffineCurvature
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint local strict concavity at critical and fractional Tukey shapes

Every direction moving either endpoint has infinite negative mean curvature.
The remaining direction has strictly positive shape information. The
one-sided curvature theorem makes the gap uniform over directions and
feasible trials throughout a fixed ball, eventually almost surely.

## Deviations

The true support is (0,2), with fixed shape in [1/2,1). Concavity is in
inverse affine coordinates. This local statement supplies no global
consistency assumption or estimator limit.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular.Joint
open OneSidedCurvature

variable {s : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem inverse_moments (hs : 1 / 2 ≤ s) (h1 : s < 1) :
    ¬ Integrable (fun x : ℝ ↦ x⁻¹ ^ 2) (law (subuniformParam s)) ∧
    ¬ Integrable (fun x : ℝ ↦ (2-x)⁻¹ ^ 2) (law (subuniformParam s)) := by
  have hs0 : 0 < s := by linarith
  have he := (subuniform_edge_law hs0 h1).1
  have hl := inverse_square_not_integrable (y := id) measurable_id he.distance_pos
    he.coefficient_pos (show 1/s ≤ 2 by rw [div_le_iff₀ hs0]; linarith) he.tail
  refine ⟨hl,fun h ↦ hl ?_⟩
  rw [← subuniform_reflect_law hs0 h1]
  exact (integrable_map_measure (by fun_prop)
    (by fun_prop : Measurable fun x : ℝ ↦ 2-x).aemeasurable).mpr h

private theorem upper {p r C k : ℝ}
    (hb : ∀ t ∈ Icc p r, ∀ y ∈ Ioo (0 : ℝ) 2, ∀ a b : ℝ,
      H (t,y) (a,b) (a,b) ≤ C*a^2 - k*(b/nearestEdge y)^2)
    {x : ℝ} {q : E} (hq : q ∈ valid x) (ht : q.1 ∈ Icc p r) (v : E) :
    curvature x q v ≤ C*v.1^2 - k*((v.2.1*x+v.2.2)/nearestEdge (point x q).2)^2 := by
  rw [curvature_eq hq,raw]
  exact (add_le_of_nonpos_left (neg_nonpos.mpr (sq_nonneg _))).trans
    (hb q.1 ht _ hq.2.2 v.1 (v.2.1*x+v.2.2))

private theorem mean_negative (hs : 1 / 2 ≤ s) (h1 : s < 1) (v : E)
    (hv : v ∈ Metric.sphere (0 : E) 1)
    (hi : Integrable (fun x ↦ curvature x (truth s) v) (law (subuniformParam s))) :
    (∫ x, curvature x (truth s) v ∂law (subuniformParam s)) < 0 := by
  have hs0 : 0 < s := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap hs0 h1)
  obtain ⟨C,_,k,hk,hb⟩ := uniform_pole hs0 h1
  obtain ⟨hl,hr⟩ := inverse_moments hs h1
  have hsup := subuniform_support hs0 h1
  have ha : v.2.1 = 0 ∧ v.2.2 = 0 := by
    apply affine_stationary_of_integrable (by norm_num : (0 : ℝ) < 2) hsup hl hr
      (integrable_const (C*v.1^2)) hk _ hi
    filter_upwards [hsup] with x hx
    have h := upper hb (truth_valid hs0 h1 hx) ⟨le_rfl,le_rfl⟩ v
    rw [point_truth] at h
    exact h
  have hne : v.1 ≠ 0 := by
    intro h
    have hv0 : v = 0 := Prod.ext h (Prod.ext ha.1 ha.2)
    simp [hv0] at hv
  have he : (fun x ↦ curvature x (truth s) v) =ᵐ[law (subuniformParam s)]
      fun x ↦ MovingShape.hess s x * v.1^2 := by
    filter_upwards [hsup] with x hx
    rw [curvature_eq (truth_valid hs0 h1 hx),raw,point_truth]
    have hw : point x v = (v.1,0) := by simp [point,ha.1,ha.2]
    rw [hw,expand hs0 h1 hx]
    simp [ha.1]
  rw [integral_congr_ae he,integral_mul_const,MovingShape.hess_mean hs0 h1]
  exact mul_neg_of_neg_of_pos (neg_neg_of_pos
    (physicalFixedEndpointShapeScore_variance_pos hs0 h1)) (sq_pos_of_ne_zero hne)

theorem negative (hs : 1 / 2 ≤ s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    NegativeOn sample (truth s) valid curvature (Metric.sphere 0 1) := by
  have hs0 : 0 < s := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap hs0 h1)
  obtain ⟨p,hp,hps⟩ := exists_between hs0
  obtain ⟨r,hsr,hr⟩ := exists_between h1
  obtain ⟨C,hC,k,hk,hb⟩ := uniform_pole hp hr
  obtain ⟨R,hR,hsub⟩ := Metric.mem_nhds_iff.mp
    ((continuous_fst.continuousAt (x := truth s)).preimage_mem_nhds
      (show Icc p r ∈ 𝓝 (truth s).1 from Icc_mem_nhds hps hsr))
  refine uniform_negative_event sample (isCompact_sphere _ _) hR
    ((subuniform_support hs0 h1).mono fun _ hx ↦ truth_valid hs0 h1 hx)
    valid_open (fun q _ ↦ valid_measurable q) (fun q _ v _ ↦ curvature_measurable q v)
    (fun x z hz ↦ (curvature_cont x hz.1.1).continuousWithinAt)
    (integrable_const C) ?_ (mean_negative hs h1)
  filter_upwards [] with x q hq v hv
  rw [Metric.mem_sphere,dist_zero_right,Prod.norm_def] at hv
  have hv1 : |v.1| ≤ 1 := by rw [← Real.norm_eq_abs,← hv]; exact le_max_left _ _
  have hv2 : v.1^2 ≤ 1 := by simpa using pow_le_pow_left₀ (abs_nonneg _) hv1 2
  exact (upper hb hq.1 (hsub hq.2) v).trans
    ((sub_le_self _ (by positivity)).trans (mul_le_of_le_one_right hC.le hv2))

theorem strictConcave_event [IsProbabilityMeasure P] (hs : 1 / 2 ≤ s) (h1 : s < 1)
    (sample : IIDSample P (law (subuniformParam s))) :
    ∃ r > 0, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ (feasible sample valid (truth s) r n ω)
          (fun q ↦ ∑ i ∈ Finset.range n, log (density (sample.obs i ω) (param q))) := by
  have hc (r : ℝ) (_ : r ∈ Ioc (0 : ℝ) 1) (n : ℕ) (ω : Ω) :
      Convex ℝ (feasible sample valid (truth s) r n ω) :=
    (convex_ball _ _).inter (fun _ hp _ hq _ _ ha hb hab i hi ↦
      valid_convex _ (hp i hi) (hq i hi) ha hb hab)
  obtain ⟨r,hr,G,hG⟩ := (negative hs h1 sample).strictConcave_event lines one_pos hc
  exact ⟨r,hr.1,G,hG⟩

end Asymptotics.TukeyLambdaRegular.Joint
