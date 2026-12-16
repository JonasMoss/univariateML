module

public import Asymptotics.Families.ParetoThresholdTransfer
import all Asymptotics.Edge.CurvatureSelection

set_option linter.style.header false

/-!
# Pareto curvature with one free nuisance coordinate

The same line derivative and one-sided Hessian bound work for either
physical scale or upper shape. When the lower exponent is at most two,
only the pure nuisance direction needs a finite negative mean. Above two
the caller supplies the usual regular test in all directions.

## Deviations

The local chart uses outward displacement and one positive coordinate.
The power and lower shape are fixed with product above one. This is
a neighborhood result and requires separate global localization.
-/

public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.ParetoJointCurvature

open EndpointCurvature OneSidedCurvature ParetoClanMoving

local notation "Z" => ℝ × ℝ

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

private def valid (x : ℝ) : Set Z := {z | 0 < x + z.1 ∧ 0 < z.2}

inductive Free where
  | scale
  | shape

@[expose] def Free.pick {α : Type*} (j : Free) (a b : α) :=
  match j with
  | .scale => a
  | .shape => b

variable (j : Free)

@[expose] noncomputable def term (p : GB2.Parameter) (x : ℝ) (z : Z) : ℝ :=
  log (density (-z.1) (j.pick z.2 (p 3)) (p 0) (p 1) (j.pick (p 2) z.2) x)

@[expose] noncomputable def curv (p : GB2.Parameter) (x : ℝ) (z w : Z) : ℝ :=
  paretoH (p 0) (p 1) (x + z.1) (j.pick z.2 (p 3)) (j.pick (p 2) z.2)
    w.1 (j.pick w.2 0) (j.pick 0 w.2)

private noncomputable def slope (p : GB2.Parameter) (x : ℝ) (z w : Z) : ℝ :=
  deriv (fun t : ℝ ↦ term j p x (z + t • w)) 0

private theorem slope_eq (p : GB2.Parameter) (x : ℝ) (z w : Z) (t : ℝ) :
    slope j p x (z + t • w) w = deriv (fun u : ℝ ↦ term j p x (z + u • w)) t := by
  have he : (fun u : ℝ ↦ term j p x (z + t • w + u • w)) =
      fun u : ℝ ↦ term j p x (z + (t + u) • w) := by
    funext u
    rw [add_smul, add_assoc]
  rw [slope, he, deriv_comp_const_add (f := fun u : ℝ ↦ term j p x (z + u • w)), add_zero]

private theorem curv_hom (p : GB2.Parameter) (x : ℝ) (z w : Z) (hw : w ≠ 0) :
    ‖w‖ ^ 2 * curv j p x z (‖w‖⁻¹ • w) = curv j p x z w := by
  have hn := norm_ne_zero_iff.mpr hw
  cases j <;> simp only [curv, Free.pick, paretoH, Prod.smul_fst, Prod.smul_snd,
    smul_eq_mul, div_eq_mul_inv] <;> field_simp <;> ring

private theorem lines (hp : p ∈ GB2.domain) :
    LineDerivatives valid (term j p) (slope j p) (curv j p) := by
  intro x z w t hw ht
  let Y (u : ℝ) := x + (z + u • w).1
  let S (u : ℝ) := j.pick (z + u • w).2 (p 3)
  let Q (u : ℝ) := j.pick (p 2) (z + u • w).2
  have hy : 0 < Y t := ht.1
  have hs : 0 < S t := by
    cases j
    · exact ht.2
    · exact hp.2.2.2
  have hq : 0 < Q t := by
    cases j
    · exact hp.2.2.1
    · exact ht.2
  have hY : Jet Y t w.1 0 := by
    simpa only [Y, Prod.fst_add, Prod.smul_fst, smul_eq_mul, add_assoc, mul_comm w.1]
      using Jet.affine (x + z.1) w.1 t
  have hA : Jet (fun u : ℝ ↦ (z + u • w).2) t w.2 0 := by
    simpa only [Prod.snd_add, Prod.smul_snd, smul_eq_mul, mul_comm w.2]
      using Jet.affine z.2 w.2 t
  have hS : Jet S t (j.pick w.2 0) 0 := by
    cases j
    · exact hA
    · exact Jet.const _ _
  have hQ : Jet Q t (j.pick 0 w.2) 0 := by
    cases j
    · exact Jet.const _ _
    · exact hA
  obtain ⟨d,hj⟩ := pareto_jet (g := p 0) hY hS hQ hy hs hq hp.2.1
  have he : (fun u : ℝ ↦ term j p x (z + u • w)) =ᶠ[𝓝 t]
      (fun u ↦ pareto (p 0) (p 1) (Y u) (S u) (Q u)) := by
    filter_upwards [hY.first.continuousAt.eventually (lt_mem_nhds hy),
      hQ.first.continuousAt.eventually (lt_mem_nhds hq)] with u hu hqu
    have hu' : -(z + u • w).1 < x := by
      change 0 < x + (z + u • w).1 at hu
      linarith
    rw [term, density, ite_eq_left hu', log_exp, sub_neg_eq_add, pareto_eq hp.2.1 hqu]
  simp only [slope_eq, curv_hom j p x _ w hw]
  have hd := hj.first.congr_of_eventuallyEq he
  exact ⟨hd.differentiableAt.hasDerivAt, hj.second.congr_of_eventuallyEq he.deriv⟩

theorem curv_measurable (p : GB2.Parameter) (z w : Z) :
    Measurable (fun x ↦ curv j p x z w) := by
  have hm : Measurable sigmoid := continuous_sigmoid.measurable
  unfold curv paretoH
  fun_prop

private theorem bounds {b : ℝ} {z : Z}
    (hz : z ∈ Metric.ball ((0, b) : Z) (b / 2)) :
    b / 2 < z.2 ∧ z.2 < 2 * b := by
  rw [Metric.mem_ball, Prod.dist_eq, max_lt_iff] at hz
  have h : |z.2 - b| < b / 2 := hz.2
  rw [abs_lt] at h
  constructor <;> linarith

omit [IsProbabilityMeasure P] in
private theorem negative (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (hreg : 2 < p 0 * p 1 → ∀ v ∈ Metric.sphere (0 : Z) 1,
      (∫ x, curv j p x (0, j.pick (p 3) (p 2)) v ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0)
    (hpure : ∀ {w : Z}, w ∈ Metric.sphere (0 : Z) 1 → w.1 = 0 →
      Integrable (fun x ↦ curv j p x (0, j.pick (p 3) (p 2)) w) (law 0 (p 3) (p 0) (p 1) (p 2)) →
      (∫ x, curv j p x (0, j.pick (p 3) (p 2)) w ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0)
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    NegativeOn s (0, j.pick (p 3) (p 2)) valid (curv j p) (Metric.sphere 0 1) := by
  let := law_probability 0 (s := p 3) hp.1 hp.2.1 hp.2.2.1
  have edge := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
  let b := j.pick (p 3) (p 2)
  let c := j.pick (p 2) (p 3)
  have hbj : 0 < b := by
    cases j
    · exact hp.2.2.2
    · exact hp.2.2.1
  have hcj : 0 < c := by
    cases j
    · exact hp.2.2.1
    · exact hp.2.2.2
  have hr := half_pos hbj
  have hA : 0 < (p 0 * p 1 - 1) / 4 := by linarith
  obtain ⟨C,hC⟩ := pareto_upper (lt_min hr hcj)
    (show 0 < max (2 * b) c from lt_max_of_lt_right hcj) hp.1 hp.2.1 ha
  have hb (x : ℝ) (z : Z) (hy : 0 < x + z.1)
      (hz : z ∈ Metric.ball ((0, b) : Z) (b / 2)) (v : Z)
      (hv : v ∈ Metric.sphere (0 : Z) 1) :
      curv j p x z v ≤ C - (p 0 * p 1 - 1) / 4 * (v.1 / (x + z.1)) ^ 2 := by
    rw [Metric.mem_sphere, dist_zero_right, Prod.norm_def, Real.norm_eq_abs,
      Real.norm_eq_abs] at hv
    obtain ⟨h1,h2⟩ := bounds hz
    have hfree : z.2 ∈ Icc (min (b / 2) c) (max (2 * b) c) :=
      ⟨(min_le_left _ _).trans h1.le, h2.le.trans (le_max_left _ _)⟩
    have hfixed : c ∈ Icc (min (b / 2) c) (max (2 * b) c) := ⟨min_le_right _ _, le_max_right _ _⟩
    cases j
    · exact hC _ hfree _ hfixed _ hy v.1 v.2 0 (max_le_iff.mp hv.le).1
        (max_le_iff.mp hv.le).2 (by simp)
    · exact hC _ hfixed _ hfree _ hy v.1 0 v.2 (max_le_iff.mp hv.le).1
        (by simp) (max_le_iff.mp hv.le).2
  apply uniform_negative_event s (isCompact_sphere _ _) hr _ _ _ _ _ (integrable_const C)
  · exact ae_of_all _ fun x z hz v hv ↦
      (hb x z hz.1.1 hz.2 v hv).trans (sub_le_self _ (by positivity))
  · intro v hv
    rcases le_or_gt (p 0 * p 1) 2 with ha2 | ha2
    swap
    · exact fun _ ↦ hreg ha2 v hv
    apply negative_test_of_power_edge (y := id) measurable_id edge.distance_pos
      edge.coefficient_pos (by rwa [mul_comm]) edge.tail (integrable_const C) hA
      (u := v.1) _ (hpure hv)
    filter_upwards [edge.distance_pos] with x hx
    simpa using hb x (0, b) (by simpa) (Metric.mem_ball_self hr) v hv
  · filter_upwards [edge.distance_pos] with x hx
    exact ⟨by simpa, hbj⟩
  · intro x
    exact (isOpen_lt continuous_const (continuous_const.add continuous_fst)).inter
      (isOpen_lt continuous_const continuous_snd)
  · intro z _
    change MeasurableSet ({x : ℝ | 0 < x + z.1} ∩ {x : ℝ | 0 < z.2})
    apply MeasurableSet.inter
    · exact measurableSet_lt measurable_const (measurable_id.add measurable_const)
    · exact measurableSet_lt measurable_const measurable_const
  · exact fun z _ w _ ↦ curv_measurable j p z w
  · intro x z hz
    have hy : x + z.1.1 ≠ 0 := hz.1.1.1.ne'
    apply ContinuousAt.continuousWithinAt
    cases j
    · have hs := hz.1.1.2.ne'
      simp only [curv, paretoH, Free.pick]
      fun_prop
    · have hs : p 3 ≠ 0 := hp.2.2.2.ne'
      have hq : 0 < z.1.2 := hz.1.1.2
      have hn : ContinuousAt (fun u : Z × Z ↦ normal u.1.2 (p 1)) z := by
        have h1 := (TrGamma.analyticAt_psi (add_pos hq hp.2.1)).deriv.continuousAt
        have h2 := (TrGamma.analyticAt_psi hq).deriv.continuousAt
        exact (h1.comp (f := fun u : Z × Z ↦ u.1.2 + p 1) (by fun_prop)).sub
          (h2.comp (f := fun u : Z × Z ↦ u.1.2) (by fun_prop))
      simp only [curv, paretoH, Free.pick]
      refine ((hn.mul ?_).add ?_ |>.sub ?_).sub ?_ <;> fun_prop

omit [IsProbabilityMeasure P] in
private theorem feasible_eq
    {ν : Measure ℝ} {b : ℝ} (s : IIDSample P ν)
    {r : ℝ} (hr : r ∈ Ioc 0 (b / 2)) (n : ℕ) (ω : Ω) :
    feasible s valid (0, b) r n ω =
      Metric.ball ((0, b) : Z) r ∩ {z | ∀ i : Fin n, 0 < s.obs i ω + z.1} := by
  ext z
  constructor
  · exact fun h ↦ ⟨h.1, fun i ↦ (h.2 i.1 (Finset.mem_range.mpr i.2)).1⟩
  · intro h
    have hpos := hr.1.trans_le hr.2
    exact ⟨h.1, fun i hi ↦ ⟨h.2 ⟨i,Finset.mem_range.mp hi⟩,
      hpos.trans (bounds (Metric.ball_subset_ball hr.2 h.1)).1⟩⟩

/-- Strict concavity on all feasible points in a fixed ball, simultaneously
for all sufficiently large sample sizes almost surely. -/
theorem strictConcave_of_test (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (hreg : 2 < p 0 * p 1 → ∀ v ∈ Metric.sphere (0 : Z) 1,
      (∫ x, curv j p x (0, j.pick (p 3) (p 2)) v ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0)
    (hpure : ∀ {w : Z}, w ∈ Metric.sphere (0 : Z) 1 → w.1 = 0 →
      Integrable (fun x ↦ curv j p x (0, j.pick (p 3) (p 2)) w) (law 0 (p 3) (p 0) (p 1) (p 2)) →
      (∫ x, curv j p x (0, j.pick (p 3) (p 2)) w ∂law 0 (p 3) (p 0) (p 1) (p 2)) < 0)
    (s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ
          (Metric.ball ((0, j.pick (p 3) (p 2)) : Z) r ∩ {z | ∀ i : Fin n, 0 < s.obs i ω + z.1})
          (fun z ↦ ∑ i : Fin n, term j p (s.obs i ω) z) := by
  have hpj : 0 < j.pick (p 3) (p 2) := by
    cases j
    · exact hp.2.2.2
    · exact hp.2.2.1
  have hc : ∀ r ∈ Ioc 0 (j.pick (p 3) (p 2) / 2), ∀ n ω,
      Convex ℝ (feasible s valid (0, j.pick (p 3) (p 2)) r n ω) := by
    intro r hr n ω
    rw [feasible_eq s hr, ofPred_forall]
    refine (convex_ball _ _).inter (convex_iInter fun i ↦ ?_)
    intro u hu v hv a b ha' hb hab
    change 0 < s.obs i ω + (a * u.1 + b * v.1)
    rw [show s.obs i ω + (a * u.1 + b * v.1) =
        a * (s.obs i ω + u.1) + b * (s.obs i ω + v.1) by linear_combination -s.obs i ω * hab]
    exact (convex_Ioi (𝕜 := ℝ) (0 : ℝ)) hu hv ha' hb hab
  obtain ⟨r,hr,G,hG,hg,hstrict⟩ := (negative j hp ha hreg hpure s).strictConcave_event
    (lines j hp) (half_pos hpj) hc
  refine ⟨r,hr.1,G,hG,hg,fun n ω hω ↦ ?_⟩
  rw [← feasible_eq s hr]
  have he : (fun z ↦ ∑ i : Fin n, term j p (s.obs i ω) z) =
      fun z ↦ ∑ i ∈ Finset.range n, term j p (s.obs i ω) z := by
    funext z
    exact Fin.sum_univ_eq_sum_range (fun i ↦ term j p (s.obs i ω) z) n
  rw [he]
  exact hstrict n ω hω

omit [IsProbabilityMeasure P] in
theorem add_localization {z : Z} {x : ℕ → Ω → Z} (hx : Consistent P x z)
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

end Asymptotics.ParetoJointCurvature
end
