module

public import Asymptotics.Endpoint.RareWindowMixed
public import Asymptotics.Threshold.Joint
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Threshold.Joint
import Mathlib.MeasureTheory.Measure.Portmanteau
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false

/-!
# Joint limits from avoidance probabilities and a score limit

The same sample supplies both coordinates of an extreme statistic and
the score. Upper quadrants correspond to missing a rare set. Only the
limiting expected number of hits enters the independence argument.

## Deviations

The score is a fixed square-integrable function. Neither independence of
the two extreme coordinates nor pointwise shrinkage of the rare sets is required.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E]

/-- The no-hit event and the regular score have a product limit on
every continuity set of the limiting score. -/
theorem avoidance_score (s : IIDSample P ν) {g : ℝ → E} (hg : Measurable g)
    (h2 : MemLp g 2 ν) {Q : Measure E} [IsProbabilityMeasure Q]
    (hc : TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P) Q)
    {B : ℕ → Set ℝ} (hB : ∀ n, MeasurableSet (B n)) {k : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * ν.real (B n)) atTop (𝓝 k))
    (A : Set E) (hA : MeasurableSet A) (hbd : Q (frontier A) = 0) :
    Tendsto (fun n ↦ P.real ({ω | ∀ i < n, s.obs i ω ∉ B n} ∩
      (normalizedScore s g n ⁻¹' A))) atTop (𝓝 (Real.exp (-k) * Q.real A)) := by
  let w (n : ℕ) := (B n).indicator (fun _ ↦ (-1 : ℝ))
  have hw (n : ℕ) : Measurable (w n) := measurable_const.indicator (hB n)
  let X (n : ℕ) (ω : Ω) := ∑ i ∈ Finset.range n, w n (s.obs i ω)
  have hx (n : ℕ) : AEMeasurable (X n) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ (hw n).comp_aemeasurable (s.law i).aemeasurable
  have he (n : ℕ) : X n ⁻¹' Ioi (-1) = {ω | ∀ i < n, s.obs i ω ∉ B n} := by
    ext ω
    change -1 < ∑ i ∈ Finset.range n, w n (s.obs i ω) ↔ _
    constructor
    · intro h i hi hh
      have hi' := Finset.mem_range.mpr hi
      rw [← Finset.add_sum_erase _ _ hi', show w n (s.obs i ω) = -1 from indicator_of_mem hh _] at h
      have hle : (∑ j ∈ (Finset.range n).erase i, w n (s.obs j ω)) ≤ 0 := by
        exact Finset.sum_nonpos fun j _ ↦ indicator_nonpos (fun _ _ ↦ by norm_num) _
      linarith
    · intro h
      rw [Finset.sum_eq_zero (fun i hi ↦ indicator_of_notMem (h i (Finset.mem_range.mp hi)) _)]
      norm_num
  have ht : Tendsto (fun n ↦ P.real (X n ⁻¹' Ioi (-1))) atTop (𝓝 (Real.exp (-k))) := by
    have h := Real.tendsto_one_add_pow_exp_of_tendsto
      (show Tendsto (fun n : ℕ ↦ (n : ℝ) * -ν.real (B n)) atTop (𝓝 (-k)) by
        simpa only [mul_neg] using hp.neg)
    refine h.congr fun n ↦ ?_
    rw [he]
    change _ = P.real {ω | ∀ i < n, s.obs i ω ∈ (B n)ᶜ}
    rw [all_mem_prob s n (hB n).compl, probReal_compl_eq_one_sub (hB n), sub_eq_add_neg]
  simp_rw [← he]
  exact mixed_char_rectangle hx hc.forall_aemeasurable (-1) _ (Real.exp_pos _)
    (Endpoint.score_window_mixed s hg h2 hc hB hp hw
      (Eventually.of_forall fun _ _ hx ↦ indicator_of_notMem hx _) (fun _ ↦ -1) ht) A hA hbd

/-- To adjoin a score to two extreme statistics, it suffices to identify
each joint upper quadrant as the absence of observations from a set of
asymptotically known intensity. The two statistics may be dependent. -/
theorem pair_score_of_avoidance (s : IIDSample P ν) {g : ℝ → E} (hg : Measurable g)
    (h2 : MemLp g 2 ν) {Q : Measure E} [IsProbabilityMeasure Q]
    (hc : TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P) Q)
    {X : ℕ → Ω → ℝ × ℝ} (hx : ∀ n, AEMeasurable (X n) P)
    {F : Measure (ℝ × ℝ)} [IsProbabilityMeasure F]
    (h : ∀ a b : ℝ, ∃ (B : ℕ → Set ℝ) (k : ℝ), (∀ n, MeasurableSet (B n)) ∧
      Tendsto (fun n : ℕ ↦ (n : ℝ) * ν.real (B n)) atTop (𝓝 k) ∧
      F.real (Ioi a ×ˢ Ioi b) = Real.exp (-k) ∧
      ∀ᶠ n in atTop, X n ⁻¹' (Ioi a ×ˢ Ioi b) =ᵐ[P] {ω | ∀ i < n, s.obs i ω ∉ B n}) :
    TendstoInDistribution (fun n ω ↦ (X n ω, normalizedScore s g n ω)) atTop id
      (fun _ ↦ P) (F.prod Q) := by
  let S := {s : Set ℝ | ∃ a b : ℝ, a < b ∧ Ioc a b = s}
  let T := {s : Set E | MeasurableSet s ∧ Q (frontier s) = 0}
  have hS : IsPiSystem S := isPiSystem_Ioc (id : ℝ → ℝ) id
  have hT : IsPiSystem T := by
    intro a ha b hb _
    refine ⟨ha.1.inter hb.1, measure_mono_null (frontier_inter_subset a b) ?_⟩
    exact measure_union_null (measure_mono_null inter_subset_left ha.2)
      (measure_mono_null inter_subset_right hb.2)
  let Y (n : ℕ) (ω : Ω) := (X n ω, normalizedScore s g n ω)
  have hy (n) : AEMeasurable (Y n) P := (hx n).prodMk (hc.forall_aemeasurable n)
  refine ⟨hy, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure ((ℝ × ℝ) × E) := ⟨P.map (Y n), inferInstance⟩
  let q : ProbabilityMeasure ((ℝ × ℝ) × E) := ⟨F.prod Q, inferInstance⟩
  have hq : (⟨(F.prod Q).map id, inferInstance⟩ : ProbabilityMeasure ((ℝ × ℝ) × E)) = q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  apply ((hS.prod hS).prod hT).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_, ⟨_, ⟨a,b,_,rfl⟩, _, ⟨c,d,_,rfl⟩, rfl⟩, _, ⟨hB,_⟩, rfl⟩
    exact (measurableSet_Ioc.prod measurableSet_Ioc).prod hB
  · intro U hU x hx'
    obtain ⟨v,hv,w,hw,hsub⟩ := mem_nhds_prod_iff.mp (hU.mem_nhds hx')
    obtain ⟨v₁,h₁,v₂,h₂,hv'⟩ := mem_nhds_prod_iff.mp hv
    obtain ⟨a,b,hab,hn₁,hs₁⟩ := ioc_inside h₁
    obtain ⟨c,d,hcd,hn₂,hs₂⟩ := ioc_inside h₂
    obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp hw
    obtain ⟨r',hr',hnull⟩ := exists_null_frontier_thickening Q {x.2} hr
    rw [Metric.thickening_singleton] at hnull
    exact ⟨(Ioc a b ×ˢ Ioc c d) ×ˢ Metric.ball x.2 r',
      ⟨_, ⟨_, ⟨a,b,hab,rfl⟩, _, ⟨c,d,hcd,rfl⟩,rfl⟩, _,
        ⟨Metric.isOpen_ball.measurableSet,hnull⟩,rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_,mem_nhds_prod_iff.mpr ⟨_,hn₁,_,hn₂,subset_rfl⟩,
        _,Metric.ball_mem_nhds _ hr'.1,subset_rfl⟩,
      (prod_mono ((prod_mono hs₁ hs₂).trans hv')
        ((Metric.ball_subset_ball hr'.2.le).trans hrsub)).trans hsub⟩
  · rintro _ ⟨_, ⟨_, ⟨a,b,hab,rfl⟩, _, ⟨c,d,hcd,rfl⟩, rfl⟩, A, ⟨hA,hbd⟩, rfl⟩
    let R (m : ProbabilityMeasure ((ℝ × ℝ) × E)) (u v : Set ℝ) :=
      (m : Measure ((ℝ × ℝ) × E)).real ((u ×ˢ v) ×ˢ A)
    have hh (t u : ℝ) : Tendsto (fun n ↦ R (μ n) (Ioi t) (Ioi u))
        atTop (𝓝 (R q (Ioi t) (Ioi u))) := by
      obtain ⟨B,k,hB,hp,he,hx'⟩ := h t u
      change Tendsto _ _ (𝓝 ((F.prod Q).real ((Ioi t ×ˢ Ioi u) ×ˢ A)))
      rw [measureReal_prod_prod, he]
      refine (avoidance_score s hg h2 hc hB hp A hA hbd).congr' ?_
      filter_upwards [hx'] with n hn
      change _ = (P.map (Y n)).real _
      rw [measureReal_def, measureReal_def, Measure.map_apply_of_aemeasurable (hy n)
        ((measurableSet_Ioi.prod measurableSet_Ioi).prod hA)]
      exact congrArg ENNReal.toReal (measure_congr (by
        filter_upwards [hn] with ω hω
        exact and_congr hω.symm Iff.rfl))
    have hr (m : ProbabilityMeasure ((ℝ × ℝ) × E)) :
        R m (Ioc a b) (Ioc c d) =
          (R m (Ioi a) (Ioi c) - R m (Ioi a) (Ioi d)) -
          (R m (Ioi b) (Ioi c) - R m (Ioi b) (Ioi d)) := by
      have aux (t : ℝ) : R m (Ioi t) (Ioc c d) =
          R m (Ioi t) (Ioi c) - R m (Ioi t) (Ioi d) := by
        unfold R
        rw [← measureReal_sdiff
          (prod_mono_left (prod_mono_right (Ioi_subset_Ioi hcd.le)))
          ((measurableSet_Ioi.prod measurableSet_Ioi).prod hA)]
        simp [prod_sdiff_prod, Ioi_sdiff_Ioi]
      rw [← aux, ← aux]
      unfold R
      rw [← measureReal_sdiff
        (prod_mono_left (prod_mono_left (Ioi_subset_Ioi hab.le)))
        ((measurableSet_Ioi.prod measurableSet_Ioc).prod hA)]
      simp [prod_sdiff_prod, Ioi_sdiff_Ioi]
    have ht : Tendsto (fun n ↦ R (μ n) (Ioc a b) (Ioc c d)) atTop
        (𝓝 (R q (Ioc a b) (Ioc c d))) := by
      simp_rw [hr]
      exact ((hh a c).sub (hh a d)).sub ((hh b c).sub (hh b d))
    have ht' := tendsto_real_toNNReal ht
    simpa only [R, ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using ht'

end Asymptotics.Threshold
end
end
