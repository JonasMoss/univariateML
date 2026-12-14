module

public import Asymptotics.Edge.OneSidedCurvature
public import Asymptotics.Basic.Limit
public import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false

/-!
# From negative directional curvature to exact selection

For a log likelihood on the feasible part of a ball, only derivatives along
feasible chords are needed. The sphere bound is evaluated at the normalized
chord direction. A local maximum in this part beats every other point there.

## Deviations

The feasible part must be convex. Localization of global competitors and
existence of the proposed local maximum are separate inputs. No smoothness
across the support boundary is required.
-/

public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.OneSidedCurvature

variable {E X : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- Directional derivatives at feasible points. The score is the derivative
along the unnormalized direction, and the Hessian is tested on unit vectors. -/
def LineDerivatives (D : X → Set E) (L : X → E → ℝ) (score H : X → E → E → ℝ) : Prop :=
  ∀ (x : X) (q w : E) (t : ℝ), w ≠ 0 → q + t • w ∈ D x →
    HasDerivAt (fun u ↦ L x (q + u • w)) (score x (q + t • w) w) t ∧
    HasDerivAt (fun u ↦ score x (q + u • w) w)
      (‖w‖ ^ 2 * H x (q + t • w) (‖w‖⁻¹ • w)) t

theorem strictConcave_of_negative {D : X → Set E} {L : X → E → ℝ}
    {score H : X → E → E → ℝ} (hd : LineDerivatives D L score H)
    {n : ℕ} (x : ℕ → X) {K : Set E} (hc : Convex ℝ K)
    (hK : ∀ q ∈ K, ∀ i ∈ Finset.range n, q ∈ D (x i))
    (hneg : ∀ q ∈ K, ∀ v ∈ Metric.sphere (0 : E) 1,
      (∑ i ∈ Finset.range n, H (x i) q v) < 0) :
    StrictConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n, L (x i) q) := by
  refine ⟨hc, ?_⟩
  intro p hp r hr hpr a b ha hb hab
  let w := r - p
  have hw : w ≠ 0 := sub_ne_zero.mpr hpr.symm
  let q (t : ℝ) := p + t • w
  let f (t : ℝ) := ∑ i ∈ Finset.range n, L (x i) (q t)
  let g (t : ℝ) := ∑ i ∈ Finset.range n, score (x i) (q t) w
  have he (t : ℝ) : q t = (1 - t) • p + t • r := by unfold q w; module
  have hq (t) (ht : t ∈ Icc (0 : ℝ) 1) : q t ∈ K := by
    rw [he]
    exact hc hp hr (sub_nonneg.mpr ht.2) ht.1 (sub_add_cancel _ _)
  have hf (t) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt f (g t) t :=
    HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦
      (hd (x i) p w t hw (hK _ (hq t ht) i hi)).1
  have hv : ‖w‖⁻¹ • w ∈ Metric.sphere (0 : E) 1 := by
    rw [Metric.mem_sphere,dist_zero_right,norm_smul,Real.norm_eq_abs,abs_of_pos
      (inv_pos.mpr (norm_pos_iff.mpr hw)),inv_mul_cancel₀ (norm_ne_zero_iff.mpr hw)]
  have hs : StrictConcaveOn ℝ (Icc (0 : ℝ) 1) f := by
    apply strictConcaveOn_of_deriv2_neg (convex_Icc _ _)
    · exact fun t ht ↦ (hf t ht).continuousAt.continuousWithinAt
    intro t ht
    have ht' := interior_subset ht
    have hfg : deriv f =ᶠ[𝓝 t] g := by
      filter_upwards [mem_interior_iff_mem_nhds.mp ht] with u hu
      exact (hf u hu).deriv
    have hg : HasDerivAt g
        (‖w‖ ^ 2 * ∑ i ∈ Finset.range n, H (x i) (q t) (‖w‖⁻¹ • w)) t := by
      rw [Finset.mul_sum]
      exact HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦
        (hd (x i) p w t hw (hK _ (hq t ht') i hi)).2
    change deriv (deriv f) t < 0
    rw [hfg.deriv_eq,hg.deriv]
    exact mul_neg_of_pos_of_neg (pow_pos (norm_pos_iff.mpr hw) _) (hneg _ (hq t ht') _ hv)
  have hh := hs.2 (show (0:ℝ) ∈ Icc 0 1 by norm_num) (show (1:ℝ) ∈ Icc 0 1 by norm_num)
    (by norm_num : (0:ℝ) ≠ 1) ha hb hab
  have h0 : q 0 = p := by simp [q]
  have h1 : q 1 = r := by simp [q,w]
  have hb' : q b = a • p + b • r := by rw [he,show 1 - b = a by linarith]
  simp only [smul_eq_mul,mul_zero,zero_add,mul_one] at hh ⊢
  simpa only [f,h0,h1,hb'] using hh

/-- Relative local optimality suffices even when the feasible region has
a boundary. Every other feasible point has strictly smaller value. -/
theorem beats_of_local {K : Set E} {f : E → ℝ} (hc : StrictConcaveOn ℝ K f)
    {x y : E} (hx : x ∈ K) (hm : IsLocalMaxOn f K x) (hy : y ∈ K) (hne : x ≠ y) :
    f y < f x := by
  obtain ⟨U,hU,hu⟩ := mem_nhdsWithin_iff_exists_mem_nhds_inter.mp
    (show {q | f q ≤ f x} ∈ 𝓝[K] x from hm)
  let q (t : ℝ) := (1 - t) • x + t • y
  have hq : Continuous q := by unfold q; fun_prop
  have ht : ∀ᶠ t in 𝓝[>] (0:ℝ), q t ∈ U :=
    (hq.continuousWithinAt (x:=0)).eventually (by simpa [q] using hU)
  obtain ⟨t,ht,h0,h1⟩ := (ht.and (Ioo_mem_nhdsGT (show (0:ℝ) < 1 by norm_num))).exists
  have h := hc.2 hx hy hne (sub_pos.mpr h1) h0 (sub_add_cancel 1 t)
  have hb : f (q t) ≤ f x := hu ⟨ht,hc.1 hx hy (sub_nonneg.mpr h1.le) h0.le (sub_add_cancel 1 t)⟩
  simp only [smul_eq_mul] at h
  unfold q at hb
  by_contra! hle
  linarith only [h,hb,mul_le_mul_of_nonneg_left hle h0.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
/-- On a random convex set a local solution beats every other feasible trial.
The second fit need only match the local value, which permits an extended-log
global maximizer after restriction to the common finite part. -/
theorem agreement {f : ℕ → Ω → E → ℝ} {K : ℕ → Ω → Set E}
    {G : ℕ → Set Ω} (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hc : ∀ n ω, ω ∈ G n → StrictConcaveOn ℝ (K n ω) (f n ω))
    {x y : ℕ → Ω → E}
    (hl : Tendsto (fun n ↦ P {ω | ¬ (x n ω ∈ K n ω ∧
      IsLocalMaxOn (f n ω) (K n ω) (x n ω))}) atTop (𝓝 0))
    (hg : Tendsto (fun n ↦ P {ω | ¬ (y n ω ∈ K n ω ∧
      f n ω (x n ω) ≤ f n ω (y n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0) := by
  have h := hG.add (hl.add hg)
  simp only [zero_add] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) ((measure_union_le _ _).trans
    (add_le_add le_rfl (measure_union_le _ _)))
  intro ω hne
  by_cases hw : ω ∈ G n
  · right
    by_cases ht : x n ω ∈ K n ω ∧ IsLocalMaxOn (f n ω) (K n ω) (x n ω)
    · exact Or.inr fun hb ↦ (beats_of_local (hc n ω hw) ht.1 ht.2 hb.1 hne).not_ge hb.2
    · exact Or.inl ht
  · exact Or.inl hw

omit [NormedAddCommGroup E] [NormedSpace ℝ E] in
/-- Transfer a joint limit under arbitrary sample-dependent reporting maps,
including different rates on different coordinates and exact face indicators. -/
theorem transfer {Ω' V : Type*} [MeasurableSpace Ω'] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    [NormedAddCommGroup V] [MeasurableSpace V] [BorelSpace V] [SecondCountableTopology V]
    {x y : ℕ → Ω → E}
    (he : Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0))
    (report : ℕ → Ω → E → V) {Z : Ω' → V}
    (hl : TendstoInDistribution (fun n ω ↦ report n ω (x n ω)) atTop Z (fun _ ↦ P) Q)
    (hm : ∀ n, AEMeasurable (fun ω ↦ report n ω (y n ω)) P) :
    TendstoInDistribution (fun n ω ↦ report n ω (y n ω)) atTop Z (fun _ ↦ P) Q := by
  apply limit_of_sub_tendstoInMeasure hl hm
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hxy
  simp [hxy,not_le.mpr hε] at hω

section Sample
variable [MeasurableSpace X] {ν : Measure X} {s : IIDSample P ν}
  {D : X → Set E} {p : E} {L : X → E → ℝ} {score H : X → E → E → ℝ}

/-- Restrict the random feasible domain to a deterministic ball at truth. -/
@[expose] def feasible (s : IIDSample P ν) (D : X → Set E) (p : E) (r : ℝ)
    (n : ℕ) (ω : Ω) : Set E :=
  Metric.ball p r ∩ {q | ∀ i ∈ Finset.range n, q ∈ D (s.obs i ω)}

theorem NegativeOn.strictConcave_event (h : NegativeOn s p D H (Metric.sphere 0 1))
    (hd : LineDerivatives D L score H) {R : ℝ} (hR : 0 < R)
    (hc : ∀ r ∈ Ioc 0 R, ∀ n ω, Convex ℝ (feasible s D p r n ω)) :
    ∃ r ∈ Ioc 0 R, ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ G n) ∧ ∀ n ω, ω ∈ G n →
        StrictConcaveOn ℝ (feasible s D p r n ω)
          (fun q ↦ ∑ i ∈ Finset.range n, L (s.obs i ω) q) := by
  obtain ⟨a,ha,c,hc',G,hm,hg,hneg⟩ := h
  have hr : min a R ∈ Ioc 0 R := ⟨lt_min ha hR,min_le_right _ _⟩
  let B (n : ℕ) := if 0 < n then G n else ∅
  have hB : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ B n := by
    filter_upwards [hg] with ω hw
    filter_upwards [hw,eventually_gt_atTop 0] with n hn hn'
    simpa [B,hn'] using hn
  refine ⟨_,hr,B,nullEvent_failure ?_ hB,hB,?_⟩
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
  apply strictConcave_of_negative hd (fun i ↦ s.obs i ω) (hc _ hr n ω) (fun _ hq ↦ hq.2)
  intro q hq v hv
  exact lt_of_le_of_lt
    (hneg n ω hw' q (Metric.ball_subset_ball (min_le_left a R) hq.1) hq.2 v hv)
    (mul_neg_of_neg_of_pos (neg_neg_of_pos (by positivity)) hc')

/-- Identify an already constructed local root with a global fit. Each
localization assumption is needed only for fixed sufficiently small balls.
No rates or measurability of the feasible-set supremum enter. -/
theorem NegativeOn.selection (h : NegativeOn s p D H (Metric.sphere 0 1))
    (hd : LineDerivatives D L score H) {R : ℝ} (hR : 0 < R)
    (hc : ∀ r ∈ Ioc 0 R, ∀ n ω, Convex ℝ (feasible s D p r n ω))
    {x y : ℕ → Ω → E}
    (hl : ∀ r ∈ Ioc 0 R, Tendsto (fun n ↦ P {ω | ¬ (x n ω ∈ feasible s D p r n ω ∧
      IsLocalMaxOn (fun q ↦ ∑ i ∈ Finset.range n, L (s.obs i ω) q)
        (feasible s D p r n ω) (x n ω))}) atTop (𝓝 0))
    (hg : ∀ r ∈ Ioc 0 R, Tendsto (fun n ↦ P {ω | ¬ (y n ω ∈ feasible s D p r n ω ∧
      (∑ i ∈ Finset.range n, L (s.obs i ω) (x n ω)) ≤
        ∑ i ∈ Finset.range n, L (s.obs i ω) (y n ω))}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | x n ω ≠ y n ω}) atTop (𝓝 0) := by
  obtain ⟨r,hr,G,hG,_,hstrict⟩ := h.strictConcave_event hd hR hc
  exact agreement hG hstrict (hl r hr) (hg r hr)

end Sample

end Asymptotics.OneSidedCurvature
end
