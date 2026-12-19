module

public import Asymptotics.Edge.EndpointCurvature
public import Asymptotics.Edge.CurvatureSelection
public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
public import Asymptotics.Families.ParetoClanEdge
public import Asymptotics.Families.ParetoClanThresholdScore

set_option linter.style.header false

/-!
# Strict concavity about a moving Pareto threshold

At edge exponents above one and at most two, the inverse-square pole
makes the mean curvature minus infinity. Above two the expected Hessian
equals minus the positive information. Apply the one-sided curvature
law to a scalar upper bound. This gives one fixed neighborhood where
the actual finite-sample log likelihood is strictly concave on its
feasible part with probability tending to one.

## Deviations

The coordinate is the outward displacement from the true threshold,
with all other parameters held. Global confinement and existence of a
local maximum in this neighborhood are separate questions.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoThresholdGlobal

open EndpointCurvature OneSidedCurvature

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem sum_jet {n : ℕ} (f : Fin n → ℝ → ℝ) (v : ℝ)
    (g : Fin n → ℝ) (hf : ∀ i, ∃ d k, Jet (f i) v d k ∧ k ≤ g i) (I : Finset (Fin n)) :
    ∃ d k, Jet (fun z ↦ ∑ i ∈ I, f i z) v d k ∧ k ≤ ∑ i ∈ I, g i := by
  induction I using Finset.induction_on with
  | empty => exact ⟨0, 0, by simpa using Jet.const 0 v, by simp⟩
  | @insert i I hi ih =>
    obtain ⟨a,b,hj,hb⟩ := hf i
    obtain ⟨c,d,hk,hd⟩ := ih
    simp only [Finset.sum_insert hi]
    exact ⟨_,_,hj.add hk,add_le_add hb hd⟩

/-- A one-sided bound on the scalar second derivative suffices. -/
theorem strictConcave_of_upper {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν) (hx : ∀ᵐ x ∂ν, 0 < x) {C : ℝ} {B : ℝ → ℝ}
    (hmB : Measurable B) (hcB : ∀ y, 0 < y → ContinuousAt B y)
    (hu : ∀ y, 0 < y → B y ≤ C)
    (hmean : Integrable B ν → (∫ y, B y ∂ν) < 0)
    {L : ℝ → ℝ → ℝ}
    (hL : ∀ x v, 0 < x + v → ∃ d k, Jet (L x) v d k ∧ k ≤ B (x + v)) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → StrictConcaveOn ℝ
        (Metric.ball (0 : ℝ) r ∩ {v | ∀ i : Fin n, 0 < sample.obs i ω + v})
        (fun v ↦ ∑ i : Fin n, L (sample.obs i ω) v) := by
  let H (x v _ : ℝ) := B (x + v)
  let D (x : ℝ) := {v : ℝ | 0 < x + v}
  have h : NegativeOn sample 0 D H ({0} : Set ℝ) := by
    apply uniform_negative_event sample isCompact_singleton one_pos _ _ _ _ _
      (integrable_const C)
    · exact ae_of_all _ fun x v hv _ _ ↦ hu _ hv.1
    · intro u _
      simpa [H] using hmean
    · simpa [D] using hx
    · exact fun x ↦ isOpen_lt continuous_const (continuous_const.add continuous_id)
    · exact fun v _ ↦ measurableSet_lt measurable_const (measurable_id.add measurable_const)
    · exact fun _ _ _ _ ↦ hmB.comp (measurable_id.add measurable_const)
    · intro x z hz
      have h : ContinuousAt (fun y : ℝ × ℝ ↦ x + y.1) z := by fun_prop
      exact ((hcB _ hz.1.1).comp (f := fun y : ℝ × ℝ ↦ x + y.1) h).continuousWithinAt
  obtain ⟨r,hr,a,ha,G,hm,hg,hneg⟩ := h
  let B (n : ℕ) := if 0 < n then G n else ∅
  have hB : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ B n := by
    filter_upwards [hg] with ω hw
    filter_upwards [hw,eventually_gt_atTop 0] with n hn hn'
    simpa [B,hn'] using hn
  refine ⟨r,hr,B,nullEvent_failure ?_ hB,?_⟩
  · intro n
    unfold B
    split
    · exact hm n
    · exact MeasurableSet.empty.nullMeasurableSet
  intro n ω hw
  have hn : 0 < n := by
    by_contra hn
    simp [B,hn] at hw
  have hw' : ω ∈ G n := by simpa [B,hn] using hw
  let x (i : Fin n) := sample.obs i ω
  have hc : Convex ℝ {v : ℝ | ∀ i : Fin n, 0 < x i + v} := by
    rw [ofPred_forall]
    refine convex_iInter fun i ↦ ?_
    rw [show {v : ℝ | 0 < x i + v} = Ioi (-x i) by
      ext v; simp only [mem_ofPred_eq,mem_Ioi]; constructor <;> intro h <;> linarith]
    exact convex_Ioi (𝕜 := ℝ) (-x i)
  apply strictConcaveOn_of_deriv2_neg ((convex_ball (0 : ℝ) r).inter hc)
  · intro v hv
    obtain ⟨d,k,hj,_⟩ := sum_jet (fun i : Fin n ↦ L (x i)) v
      (fun i ↦ H (x i) v 0) (fun i ↦ hL _ _ (hv.2 i)) Finset.univ
    exact hj.first.continuousAt.continuousWithinAt
  intro v hv
  obtain ⟨hv1,hv2⟩ := interior_subset hv
  obtain ⟨d,k,hj,hk⟩ := sum_jet (fun i : Fin n ↦ L (x i)) v
    (fun i ↦ H (x i) v 0) (fun i ↦ hL _ _ (hv2 i)) Finset.univ
  have he := hneg n ω hw' v hv1
    (fun i hi ↦ hv2 ⟨i,Finset.mem_range.mp hi⟩) 0 (mem_singleton _)
  rw [← Fin.sum_univ_eq_sum_range] at he
  exact hj.second.deriv.trans_lt ((hk.trans he).trans_lt
    (mul_neg_of_neg_of_pos (neg_neg_of_pos (by positivity)) ha))

/-- Scalar power-edge criterion. A negative pole in the second derivative
gives a fixed radius of strict concavity, including at exponent two. -/
theorem strictConcave_of_pole {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}
    (edge : Edge.EdgeLaw ν c α) (hα : α ≤ 2) (sample : IIDSample P ν)
    {C A : ℝ} (hA : 0 < A) {L : ℝ → ℝ → ℝ}
    (hL : ∀ x v, 0 < x + v → ∃ d k, Jet (L x) v d k ∧ k ≤ C - A * (1 / (x + v)) ^ 2) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → StrictConcaveOn ℝ
        (Metric.ball (0 : ℝ) r ∩ {v | ∀ i : Fin n, 0 < sample.obs i ω + v})
        (fun v ↦ ∑ i : Fin n, L (sample.obs i ω) v) := by
  apply strictConcave_of_upper sample edge.distance_pos (C := C)
    (B := fun y ↦ C - A * (1 / y) ^ 2) (by fun_prop) _ _ _ hL
  · intro y hy
    have := hy.ne'
    fun_prop
  · exact fun _ _ ↦ sub_le_self _ (mul_nonneg hA.le (sq_nonneg _))
  · exact negative_test_of_power_edge (y := id) measurable_id edge.distance_pos
      edge.coefficient_pos hα edge.tail (integrable_const C) hA (u := 1)
      (ae_of_all _ fun _ ↦ le_rfl) (fun he ↦ (one_ne_zero he).elim)

private theorem pareto_log_jet {p : GB2.Parameter} (hp : p ∈ GB2.domain)
    {x v : ℝ} (hv : 0 < x + v) :
    ∃ d, Jet (fun z ↦ log (ParetoClanMoving.density (-z) (p 3) (p 0) (p 1) (p 2) x))
      v d (paretoH (p 0) (p 1) (x + v) (p 3) (p 2) 1 0 0) := by
  have hl : Jet (fun z ↦ x + z) v 1 0 := by simpa using Jet.affine x 1 v
  obtain ⟨d,hj⟩ := pareto_jet (g := p 0) hl (Jet.const (p 3) v) (Jet.const (p 2) v)
    hv hp.2.2.2 hp.2.2.1 hp.2.1
  have he : (fun z ↦ log (ParetoClanMoving.density (-z) (p 3) (p 0) (p 1) (p 2) x))
      =ᶠ[𝓝 v] (fun z ↦ pareto (p 0) (p 1) (x + z) (p 3) (p 2)) := by
    filter_upwards [lt_mem_nhds (show -x < v by linarith)] with z hz
    have hx : -z < x := by linarith
    rw [ParetoClanMoving.density,ite_eq_left hx,log_exp,sub_neg_eq_add,GB2LogLaw.pareto_eq hp.2.1 hp.2.2.1]
  refine ⟨d,hj.first.congr_of_eventuallyEq he,hj.second.congr_of_eventuallyEq he.deriv,?_⟩
  filter_upwards [hj.near,eventually_eventually_nhds.mpr he] with z hz hze
  exact hz.congr_of_eventuallyEq hze

private theorem upper_jet {p : GB2.Parameter} (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ∃ C : ℝ, ∀ x v : ℝ, 0 < x + v →
      ∃ d k, Jet (fun z ↦ log (ParetoClanMoving.density (-z) (p 3) (p 0) (p 1) (p 2) x)) v d k ∧
        k ≤ C - (p 0 * p 1 - 1) / 4 * (1 / (x + v)) ^ 2 := by
  obtain ⟨C,hC⟩ := pareto_upper (lt_min hp.2.2.2 hp.2.2.1)
    (show 0 < max (p 3) (p 2) from lt_max_of_lt_left hp.2.2.2) hp.1 hp.2.1 ha
  refine ⟨C,fun x v hv ↦ ?_⟩
  obtain ⟨d,hj⟩ := pareto_log_jet hp hv
  exact ⟨d,_,hj,hC _ ⟨min_le_left _ _,le_max_left _ _⟩ _
    ⟨min_le_right _ _,le_max_right _ _⟩ _ hv _ _ _ (by simp) (by simp) (by simp)⟩

open ParetoClanMoving

/-- Uniform local strict concavity of the actual threshold log likelihood
in the distance coordinate, for Feller–Pareto including Pareto III and IV. -/
theorem strictConcave_event {p : GB2.Parameter} (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1)
    (sample : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ r > (0 : ℝ), ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → StrictConcaveOn ℝ
        (Metric.ball (0 : ℝ) r ∩ {v | ∀ i : Fin n, 0 < sample.obs i ω + v})
        (fun v ↦ ∑ i : Fin n, log (density (-v) (p 3) (p 0) (p 1) (p 2) (sample.obs i ω))) := by
  let := law_probability 0 (s := p 3) hp.1 hp.2.1 hp.2.2.1
  have edge := ParetoClanEdge.edge_law hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
  obtain ⟨C,hC⟩ := upper_jet hp ha
  rcases le_or_gt (p 0 * p 1) 2 with ha2 | ha2
  · exact strictConcave_of_pole edge (by rwa [mul_comm]) sample
      (L := fun x v ↦ log (density (-v) (p 3) (p 0) (p 1) (p 2) x))
      (show 0 < (p 0 * p 1 - 1) / 4 by linarith) hC
  let B (y : ℝ) := ParetoClanThreshold.hessian (log y) p
  have he (y : ℝ) (hy : 0 < y) :
      B y = paretoH (p 0) (p 1) y (p 3) (p 2) 1 0 0 := by
    unfold B ParetoClanThreshold.hessian GB2.obsDerivative ParetoClanThreshold.k paretoH
    rw [show -2 * log y = -(2 * log y) by ring, exp_neg,
      show exp (2 * log y) = y ^ 2 by rw [two_mul, exp_add, exp_log hy, sq]]
    ring
  have hB : Measurable B := (ParetoClanThreshold.hessian_continuous p).measurable.comp
    Real.measurable_log
  apply strictConcave_of_upper sample edge.distance_pos (C := C) hB _ _ _
    (L := fun x v ↦ log (density (-v) (p 3) (p 0) (p 1) (p 2) x))
  · intro x v hv
    obtain ⟨d,hj⟩ := pareto_log_jet hp hv
    exact ⟨d,_,hj,(he _ hv).ge⟩
  · intro y hy
    exact (ParetoClanThreshold.hessian_continuous p).continuousAt.comp
      (Real.continuousAt_log hy.ne')
  · intro y hy
    have hy' : 0 < y + 0 := by simpa
    obtain ⟨_,k,hj,hk⟩ := hC y 0 hy'
    obtain ⟨_,hj'⟩ := pareto_log_jet hp hy'
    rw [← add_zero y, he _ hy', ← hj'.second.deriv, hj.second.deriv]
    have : 0 < p 0 * p 1 - 1 := by linarith
    exact hk.trans (sub_le_self _ (by positivity))
  · intro _
    rw [law_eq_map, integral_map (by fun_prop) hB.aestronglyMeasurable]
    simp only [B, zero_add, log_exp]
    exact (ParetoClanThreshold.mean_hessian hp ha2).trans_lt
      (neg_neg_of_pos (ParetoClanThreshold.information_pos hp ha2))

omit [IsProbabilityMeasure P] in
private theorem add_localization {x : ℕ → Ω → ℝ} (hx : Consistent P x 0)
    {r : ℝ} (hr : 0 < r) {A B : ℕ → Ω → Prop}
    (ha : Tendsto (fun n ↦ P {ω | ¬ A n ω}) atTop (𝓝 0))
    (h : ∀ n ω, x n ω ∈ Metric.ball (0 : ℝ) r → A n ω → B n ω) :
    Tendsto (fun n ↦ P {ω | ¬ B n ω}) atTop (𝓝 0) := by
  have ht := (tendstoInMeasure_iff_dist.mp hx r hr).add ha
  rw [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_cases hb : x n ω ∈ Metric.ball (0 : ℝ) r
  · exact Or.inr fun hw ↦ hω (h n ω hb hw)
  · exact Or.inl (show r ≤ dist (x n ω) 0 from le_of_not_gt hb)

/-- A consistent local fit and any consistent competitor doing at least
as well coincide with probability tending to one. All comparisons are
between feasible trials in the outward coordinate. -/
theorem outward_agreement {p : GB2.Parameter} (hp : p ∈ GB2.domain)
    (ha : 1 < p 0 * p 1)
    (sample : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2)))
    {x y : ℕ → Ω → ℝ} (hx : Consistent P x 0) (hy : Consistent P y 0)
    (hl : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + x n ω) ∧
      IsLocalMax (fun v ↦ ∑ i : Fin n,
        log (density (-v) (p 3) (p 0) (p 1) (p 2) (sample.obs i ω))) (x n ω))}) atTop (𝓝 0))
    (hg : Tendsto (fun n ↦ P {ω | ¬ ((∀ i : Fin n, 0 < sample.obs i ω + y n ω) ∧
      (∑ i : Fin n, log (density (-(x n ω)) (p 3) (p 0) (p 1) (p 2) (sample.obs i ω))) ≤
        ∑ i : Fin n, log (density (-(y n ω)) (p 3) (p 0) (p 1) (p 2) (sample.obs i ω)))})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0) := by
  obtain ⟨r,hr,G,hG,hc⟩ := strictConcave_event hp ha sample
  refine OneSidedCurvature.agreement hG hc (add_localization hx hr hl ?_)
    (add_localization hy hr hg ?_)
  · exact fun _ _ hb hw ↦ ⟨⟨hb,hw.1⟩,hw.2.isLocalMaxOn _⟩
  · exact fun _ _ hb hw ↦ ⟨⟨hb,hw.1⟩,hw.2⟩

end Asymptotics.ParetoThresholdGlobal
end
