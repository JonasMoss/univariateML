module

public import Asymptotics.Families.ParetoScaleBasic
public import Asymptotics.Families.ParetoJointCurvature
import all Asymptotics.Edge.CurvatureSelection

set_option linter.style.header false

/-!
# Local selection for a Pareto threshold with free scale

The inverse-square pole controls every direction with a nonzero endpoint
component. In the pure scale direction the second derivative is a centered
score term minus a strictly positive term. This proves a uniform strict
concavity event and identifies a consistent local fit with any consistent
feasible competitor attaining at least its likelihood.

## Deviations

The coordinates are the outward endpoint displacement and the physical
scale. Shapes are held fixed. Above exponent two the negative mean
curvature test is a separate input.
Consistency and feasibility of the fits enter separately.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoScaleGlobal

open EndpointCurvature OneSidedCurvature ParetoClanMoving

open ParetoJointCurvature (add_localization)

local notation "Z" => ℝ × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

private noncomputable def curv (p : GB2.Parameter) (x : ℝ) (z w : Z) : ℝ :=
  paretoH (p 0) (p 1) (x + z.1) z.2 (p 2) w.1 w.2 0

private theorem curv_measurable (p : GB2.Parameter) (z w : Z) :
    Measurable (fun x ↦ curv p x z w) :=
  ParetoJointCurvature.curv_measurable .scale p z w

private theorem scale_negative (hp : p ∈ GB2.domain)
    {w : Z} (hw : w ∈ Metric.sphere (0 : Z) 1) (hzero : w.1 = 0)
    (hi : Integrable (fun x ↦ curv p x (0, p 3) w) (law 0 (p 3) (p 0) (p 1) (p 2))) :
    (∫ x, curv p x (0, p 3) w ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0 := by
  let := GB2.law_isProbabilityMeasure hp
  have hw2 : w.2 ≠ 0 := by
    intro he
    have : w = 0 := Prod.ext hzero he
    simp [this] at hw
  rw [law_eq_map, integrable_map_measure (curv_measurable p _ w).aestronglyMeasurable
    (by fun_prop)] at hi
  rw [law_eq_map, integral_map (by fun_prop) (curv_measurable p _ w).aestronglyMeasurable]
  let H (y : ℝ) := curv p (0 + exp y) (0, p 3) w
  let B (y : ℝ) := GB2.score y p 3 * (-(w.2 ^ 2) / p 3)
  have hm := GB2.scoreMoments hp
  have hsi : Integrable (fun y ↦ GB2.score y p 3) (GB2.law p) := by
    simpa [EuclideanSpace.inner_single_right] using
      (hm.square_integrable (EuclideanSpace.single 3 1)).integrable (by norm_num)
  have hs0 : (∫ y, GB2.score y p 3 ∂GB2.law p) = 0 := by
    simpa [EuclideanSpace.inner_single_right] using hm.centered (EuclideanSpace.single 3 1)
  have hB : Integrable B (GB2.law p) := hsi.mul_const _
  have hH : Integrable H (GB2.law p) := hi
  have hb (y : ℝ) : 0 < B y - H y := by
    let r := sigmoid (p 0 * (y - log (p 3)))
    have he : B y - H y =
        (p 1 + p 2) * r * (1 - r) * (p 0 * (w.2 / p 3)) ^ 2 := by
      simp [B,H,curv,paretoH,GB2.score,hzero,r]
      ring
    rw [he]
    exact mul_pos (mul_pos (mul_pos (add_pos hp.2.1 hp.2.2.1) (sigmoid_pos _))
      (sub_pos.mpr (sigmoid_lt_one _)))
      (sq_pos_of_ne_zero (mul_ne_zero hp.1.ne' (div_ne_zero hw2 hp.2.2.2.ne')))
  have hpos : 0 < ∫ y, B y - H y ∂GB2.law p := by
    rw [integral_pos_iff_support_of_nonneg (fun y ↦ (hb y).le) (hB.sub hH),
      show Function.support (fun y ↦ B y - H y) = univ from
        Set.eq_univ_of_forall (fun y ↦ (hb y).ne'), measure_univ]
    exact one_pos
  rw [integral_sub hB hH] at hpos
  apply (sub_pos.mp hpos).trans_eq
  simp only [B, integral_mul_const, hs0, zero_mul]

/-- Strict concavity on all feasible points in a fixed ball, simultaneously
for all sufficiently large sample sizes almost surely. -/
private theorem strictConcave_of_test (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1)
    (hreg : 2 < p 0 * p 1 → ∀ v ∈ Metric.sphere (0 : Z) 1,
      (∫ x, curv p x (0, p 3) v ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0)
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ
          (Metric.ball ((0, p 3) : Z) r ∩ {z | ∀ i : Fin n, 0 < s.obs i ω + z.1})
          (outward p (fun i : Fin n ↦ s.obs i ω)) :=
  ParetoJointCurvature.strictConcave_of_test .scale hp ha hreg (scale_negative hp) s

/-- Strict concavity on all feasible points in a fixed ball, simultaneously
for all sufficiently large sample sizes almost surely. -/
theorem strictConcave_event (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1) (ha2 : p 0 * p 1 ≤ 2)
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ
          (Metric.ball ((0, p 3) : Z) r ∩ {z | ∀ i : Fin n, 0 < s.obs i ω + z.1})
          (outward p (fun i : Fin n ↦ s.obs i ω)) := by
  exact strictConcave_of_test hp ha (fun h ↦ (ha2.not_gt h).elim) s

/-- A consistent feasible local maximum agrees with any consistent
feasible competitor with at least as large a likelihood. -/
theorem outward_agreement (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1) (ha2 : p 0 * p 1 ≤ 2)
    (sample : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2)))
    {x y : ℕ → Ω → Z} (hx : Consistent P x (0, p 3)) (hy : Consistent P y (0, p 3))
    (hl : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + (x n ω).1) ∧
      IsLocalMax (outward p (fun i : Fin n ↦ sample.obs i ω)) (x n ω))}) atTop (𝓝 0))
    (hg : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + (y n ω).1) ∧
      outward p (fun i : Fin n ↦ sample.obs i ω) (x n ω) ≤
        outward p (fun i : Fin n ↦ sample.obs i ω) (y n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0) := by
  obtain ⟨r,hr,G,hG,_,hc⟩ := strictConcave_event hp ha ha2 sample
  refine OneSidedCurvature.agreement hG hc (add_localization hx hr hl ?_)
    (add_localization hy hr hg ?_)
  · exact fun _ _ hb hw ↦ ⟨⟨hb,hw.1⟩,hw.2.isLocalMaxOn _⟩
  · exact fun _ _ hb hw ↦ ⟨⟨hb,hw.1⟩,hw.2⟩

end Asymptotics.ParetoScaleGlobal
end
