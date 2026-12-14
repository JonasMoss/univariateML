module

public import Asymptotics.Families.ParetoScaleBasic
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

local notation "Z" => ℝ × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

private def valid (x : ℝ) : Set Z := {z | 0 < x + z.1 ∧ 0 < z.2}

private noncomputable def term (p : GB2.Parameter) (x : ℝ) (z : Z) : ℝ :=
  log (density (-z.1) z.2 (p 0) (p 1) (p 2) x)

private noncomputable def curv (p : GB2.Parameter) (x : ℝ) (z w : Z) : ℝ :=
  paretoH (p 0) (p 1) (x + z.1) z.2 (p 2) w.1 w.2 0

private noncomputable def slope (p : GB2.Parameter) (x : ℝ) (z w : Z) : ℝ :=
  deriv (fun t : ℝ ↦ term p x (z + t • w)) 0

private theorem slope_eq (p : GB2.Parameter) (x : ℝ) (z w : Z) (t : ℝ) :
    slope p x (z + t • w) w = deriv (fun u : ℝ ↦ term p x (z + u • w)) t := by
  have he : (fun u : ℝ ↦ term p x (z + t • w + u • w)) =
      fun u : ℝ ↦ term p x (z + (t + u) • w) := by
    funext u
    rw [add_smul, add_assoc]
  rw [slope, he, deriv_comp_const_add (f := fun u : ℝ ↦ term p x (z + u • w)), add_zero]

private theorem curv_hom (p : GB2.Parameter) (x : ℝ) (z w : Z) (hw : w ≠ 0) :
    ‖w‖ ^ 2 * curv p x z (‖w‖⁻¹ • w) = curv p x z w := by
  have hn := norm_ne_zero_iff.mpr hw
  simp only [curv, paretoH, Prod.smul_fst, Prod.smul_snd, smul_eq_mul, div_eq_mul_inv]
  field_simp
  ring

private theorem lines (hp : p ∈ GB2.domain) :
    LineDerivatives valid (term p) (slope p) (curv p) := by
  intro x z w t hw ht
  let Y (u : ℝ) := x + (z + u • w).1
  let S (u : ℝ) := (z + u • w).2
  have hy : 0 < Y t := ht.1
  have hs : 0 < S t := ht.2
  have hY : Jet Y t w.1 0 := by
    simpa only [Y, Prod.fst_add, Prod.smul_fst, smul_eq_mul, add_assoc, mul_comm w.1]
      using Jet.affine (x + z.1) w.1 t
  have hS : Jet S t w.2 0 := by
    simpa only [S, Prod.snd_add, Prod.smul_snd, smul_eq_mul, mul_comm w.2]
      using Jet.affine z.2 w.2 t
  obtain ⟨d,hj⟩ := pareto_jet (g := p 0) hY hS (Jet.const (p 2) t)
    hy hs hp.2.2.1 hp.2.1
  have he : (fun u : ℝ ↦ term p x (z + u • w)) =ᶠ[𝓝 t]
      (fun u ↦ pareto (p 0) (p 1) (Y u) (S u) (p 2)) := by
    filter_upwards [hY.first.continuousAt.eventually (lt_mem_nhds hy)] with u hu
    have hu' : -(z + u • w).1 < x := by
      change 0 < x + (z + u • w).1 at hu
      linarith
    rw [term, density, ite_eq_left hu', log_exp, sub_neg_eq_add, pareto_eq hp.2.1 hp.2.2.1]
  simp only [slope_eq, curv_hom p x _ w hw]
  have hd := hj.first.congr_of_eventuallyEq he
  exact ⟨hd.differentiableAt.hasDerivAt, hj.second.congr_of_eventuallyEq he.deriv⟩

private theorem curv_measurable (p : GB2.Parameter) (z w : Z) :
    Measurable (fun x ↦ curv p x z w) := by
  have hm : Measurable sigmoid := continuous_sigmoid.measurable
  unfold curv paretoH
  fun_prop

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

private theorem scale_bounds {z : Z}
    (hz : z ∈ Metric.ball ((0, p 3) : Z) (p 3 / 2)) :
    p 3 / 2 < z.2 ∧ z.2 < 2 * p 3 := by
  rw [Metric.mem_ball, Prod.dist_eq, max_lt_iff] at hz
  have h : |z.2 - p 3| < p 3 / 2 := hz.2
  rw [abs_lt] at h
  constructor <;> linarith

omit [IsProbabilityMeasure P] in
private theorem negative (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1)
    (hreg : 2 < p 0 * p 1 → ∀ v ∈ Metric.sphere (0 : Z) 1,
      (∫ x, curv p x (0, p 3) v ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0)
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    NegativeOn s (0, p 3) valid (curv p) (Metric.sphere 0 1) := by
  let := law_probability 0 (s := p 3) hp.1 hp.2.1 hp.2.2.1
  have edge := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
  have hr := half_pos hp.2.2.2
  have hA : 0 < (p 0 * p 1 - 1) / 4 := by linarith
  obtain ⟨C,hC⟩ := pareto_upper (lt_min hr hp.2.2.1)
    (show 0 < max (2 * p 3) (p 2) from lt_max_of_lt_right hp.2.2.1) hp.1 hp.2.1 ha
  have hb (x : ℝ) (z : Z) (hy : 0 < x + z.1)
      (hz : z ∈ Metric.ball ((0, p 3) : Z) (p 3 / 2)) (v : Z)
      (hv : v ∈ Metric.sphere (0 : Z) 1) :
      curv p x z v ≤ C - (p 0 * p 1 - 1) / 4 * (v.1 / (x + z.1)) ^ 2 := by
    rw [Metric.mem_sphere, dist_zero_right, Prod.norm_def, Real.norm_eq_abs,
      Real.norm_eq_abs] at hv
    obtain ⟨h1,h2⟩ := scale_bounds hz
    exact hC _ ⟨(min_le_left _ _).trans h1.le,h2.le.trans (le_max_left _ _)⟩ _
      ⟨min_le_right _ _,le_max_right _ _⟩ _ hy _ _ _ (max_le_iff.mp hv.le).1
      (max_le_iff.mp hv.le).2 (by simp)
  apply uniform_negative_event s (isCompact_sphere _ _) hr _ _ _ _ _ (integrable_const C)
  · exact ae_of_all _ fun x z hz v hv ↦
      (hb x z hz.1.1 hz.2 v hv).trans (sub_le_self _ (by positivity))
  · intro v hv
    rcases le_or_gt (p 0 * p 1) 2 with ha2 | ha2
    swap
    · exact fun _ ↦ hreg ha2 v hv
    apply negative_test_of_power_edge (y := id) measurable_id edge.distance_pos
      edge.coefficient_pos (by rwa [mul_comm]) edge.tail (integrable_const C) hA
      (u := v.1) _ (scale_negative hp hv)
    filter_upwards [edge.distance_pos] with x hx
    simpa using hb x (0, p 3) (by simpa) (Metric.mem_ball_self hr) v hv
  · filter_upwards [edge.distance_pos] with x hx
    exact ⟨by simpa, hp.2.2.2⟩
  · intro x
    exact (isOpen_lt continuous_const (continuous_const.add continuous_fst)).inter
      (isOpen_lt continuous_const continuous_snd)
  · intro z _
    change MeasurableSet ({x : ℝ | 0 < x + z.1} ∩ {x : ℝ | 0 < z.2})
    apply MeasurableSet.inter
    · exact measurableSet_lt measurable_const (measurable_id.add measurable_const)
    · exact measurableSet_lt measurable_const measurable_const
  · exact fun z _ w _ ↦ curv_measurable p z w
  · intro x z hz
    have hy : x + z.1.1 ≠ 0 := hz.1.1.1.ne'
    have hs : z.1.2 ≠ 0 := hz.1.1.2.ne'
    apply ContinuousAt.continuousWithinAt
    unfold curv paretoH
    fun_prop

omit [IsProbabilityMeasure P] in
private theorem feasible_eq
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2)))
    {r : ℝ} (hr : r ∈ Ioc 0 (p 3 / 2)) (n : ℕ) (ω : Ω) :
    feasible s valid (0, p 3) r n ω =
      Metric.ball ((0, p 3) : Z) r ∩ {z | ∀ i : Fin n, 0 < s.obs i ω + z.1} := by
  ext z
  constructor
  · exact fun h ↦ ⟨h.1, fun i ↦ (h.2 i.1 (Finset.mem_range.mpr i.2)).1⟩
  · intro h
    have hpos := hr.1.trans_le hr.2
    exact ⟨h.1, fun i hi ↦ ⟨h.2 ⟨i,Finset.mem_range.mp hi⟩,
      hpos.trans (scale_bounds (Metric.ball_subset_ball hr.2 h.1)).1⟩⟩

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
          (outward p (fun i : Fin n ↦ s.obs i ω)) := by
  have hc : ∀ r ∈ Ioc 0 (p 3 / 2), ∀ n ω, Convex ℝ (feasible s valid (0, p 3) r n ω) := by
    intro r hr n ω
    rw [feasible_eq s hr, ofPred_forall]
    refine (convex_ball _ _).inter (convex_iInter fun i ↦ ?_)
    intro u hu v hv a b ha' hb hab
    change 0 < s.obs i ω + (a * u.1 + b * v.1)
    rw [show s.obs i ω + (a * u.1 + b * v.1) =
        a * (s.obs i ω + u.1) + b * (s.obs i ω + v.1) by linear_combination -s.obs i ω * hab]
    exact (convex_Ioi (𝕜 := ℝ) (0 : ℝ)) hu hv ha' hb hab
  obtain ⟨r,hr,G,hG,hg,hstrict⟩ := (negative hp ha hreg s).strictConcave_event
    (lines hp) (half_pos hp.2.2.2) hc
  refine ⟨r,hr.1,G,hG,hg,fun n ω hω ↦ ?_⟩
  rw [← feasible_eq s hr]
  have he : outward p (fun i : Fin n ↦ s.obs i ω) =
      fun z ↦ ∑ i ∈ Finset.range n, term p (s.obs i ω) z := by
    funext z
    exact Fin.sum_univ_eq_sum_range (fun i ↦ term p (s.obs i ω) z) n
  rw [he]
  exact hstrict n ω hω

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

omit [IsProbabilityMeasure P] in
private theorem add_localization {z : Z} {x : ℕ → Ω → Z} (hx : Consistent P x z)
    {r : ℝ} (hr : 0 < r) {A B : ℕ → Ω → Prop}
    (ha : Tendsto (fun n ↦ P {ω | ¬ A n ω}) atTop (𝓝 0))
    (h : ∀ n ω, x n ω ∈ Metric.ball z r → A n ω → B n ω) :
    Tendsto (fun n ↦ P {ω | ¬ B n ω}) atTop (𝓝 0) := by
  have ht := (tendstoInMeasure_iff_dist.mp hx r hr).add ha
  rw [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_cases hb : x n ω ∈ Metric.ball z r
  · exact Or.inr fun hw ↦ hω (h n ω hb hw)
  · exact Or.inl (show r ≤ dist (x n ω) z from le_of_not_gt hb)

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
