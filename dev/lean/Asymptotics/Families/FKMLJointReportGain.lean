module

public import Asymptotics.Families.FKMLJointLR
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint limit of the fitted coordinates and the optimized log gain

Agreement on finitely many upper quadrants controls the distance between
the fitted endpoints and the canonical maximizers on any compact set.
This keeps each endpoint coupled to its own gain.

## Deviations
Both true shapes are strictly fractional. The gain compares an unrestricted
global fit to truth and uses the chart convention of `gain_eq_global`.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
private theorem close_of_tests {X Y : ℕ → Ω → Pair}
    (hy : BoundedInProbability P Y)
    (h : ∀ u v : ℝ, ∀ᶠ i in highProbability P,
      (u < (X i.1 i.2).1 ∧ v < (X i.1 i.2).2) ↔
      (u < (Y i.1 i.2).1 ∧ v < (Y i.1 i.2).2)) :
    TendstoInMeasure P (fun n w ↦ X n w - Y n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices hg : ∀ᶠ i in highProbability P, ‖X i.1 i.2 - Y i.1 i.2‖ < δ by
    simpa only [sub_zero,not_lt] using highProbability_iff.mp hg
  apply highProbability_of_bounded hy
  intro R _
  obtain ⟨F,hF⟩ := (isCompact_closedBall (0 : Pair) R).elim_finite_subcover
    (fun x : Pair ↦ Metric.ball x (δ / 2)) (fun _ ↦ Metric.isOpen_ball)
    (fun x _ ↦ mem_iUnion.mpr ⟨x, Metric.mem_ball_self (half_pos hδ)⟩)
  have hb (x : Pair) : ∀ᶠ i in highProbability P,
      Y i.1 i.2 ∈ Metric.ball x (δ / 2) → dist (X i.1 i.2) x ≤ δ / 2 := by
    filter_upwards [h (x.1 - δ / 2) (x.2 - δ / 2), h (x.1 + δ / 2) (x.2 - δ / 2),
      h (x.1 - δ / 2) (x.2 + δ / 2)] with i hl h₁ h₂
    intro hball
    rw [Metric.mem_ball, Prod.dist_eq, max_lt_iff, Real.dist_eq, Real.dist_eq,
      abs_lt, abs_lt] at hball
    obtain ⟨ha,hb⟩ := hl.mpr ⟨by linarith,by linarith⟩
    have hu : (X i.1 i.2).1 ≤ x.1 + δ / 2 :=
      le_of_not_gt fun he ↦ (by linarith [(h₁.mp ⟨he,hb⟩).1])
    have hv : (X i.1 i.2).2 ≤ x.2 + δ / 2 :=
      le_of_not_gt fun he ↦ (by linarith [(h₂.mp ⟨ha,he⟩).2])
    rw [Prod.dist_eq, max_le_iff, Real.dist_eq, Real.dist_eq, abs_le, abs_le]
    exact ⟨⟨by linarith,by linarith⟩,⟨by linarith,by linarith⟩⟩
  filter_upwards [(eventually_all_finset F).mpr fun x _ ↦ hb x] with i hi
  intro hi'
  obtain ⟨x,hx,hb'⟩ := mem_iUnion₂.mp
    (hF (Metric.mem_closedBall.mpr (by simpa using hi' : dist (Y i.1 i.2) 0 ≤ R)))
  rw [← dist_eq_norm]
  exact (dist_triangle_right _ _ x).trans_lt
    ((add_lt_add_of_le_of_lt (hi x hx hb') (Metric.mem_ball.mp hb')).trans_eq (add_halves δ))

theorem report_close_of_local (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart}
    (hl : LocalFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1))
    (hu : LocalFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2)) :
    TendstoInMeasure P (fun n w ↦ report t r Q n w - roots s ht hr n w)
      atTop (fun _ ↦ 0) := by
  apply close_of_tests (roots_bound s ht hr)
  intro u v
  have hd := pair_disagreement s ht hr (report t r Q) (by
    intro ε hε
    have l := residual ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hl hε
    have a := residual hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hu hε
    simpa only [report, Measure.real, Function.comp_def, ENNReal.toReal_zero] using
      (ENNReal.tendsto_toReal ENNReal.zero_ne_top).comp (highProbability_iff.mp (l.and a))) u v
  have he := (ENNReal.tendsto_ofReal hd)
  simp only [Measure.real, ENNReal.ofReal_toReal (measure_ne_top _ _), ENNReal.ofReal_zero] at he
  rw [highProbability_iff]
  refine he.congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [← poleFit_tail ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2.le⟩ _ hn,
    ← poleFit_tail ⟨by linarith [hr.1],hr.2⟩ ⟨by linarith [ht.1],ht.2.le⟩ _ hn]
  congr 1
  ext w
  simp only [mem_union,Set.mem_sdiff,mem_inter_iff,mem_preimage,mem_prod,mem_Ioi,mem_ofPred,roots]
  tauto

theorem report_close (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q) :
    TendstoInMeasure P (fun n w ↦ report t r Q n w - roots s ht hr n w)
      atTop (fun _ ↦ 0) := by
  obtain ⟨S,hS,hmax⟩ := regular_max s ht hr h
  obtain ⟨hl,hu⟩ := mle_localFits s ht hr hS (fun n w ↦ toChart t r (Q n w)) hmax
  exact report_close_of_local s ht hr hl hu

set_option maxHeartbeats 800000 in -- Compare the nested product reports under Slutsky.
/-- The full fitted vector and the gain on a single limit probability space. -/
theorem mle_report_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Maximizes (leftGaps s t r) Q) :
    TendstoInDistribution
      (fun n w ↦ ((report t r Q n w, fluctuation t r Q n w), gain s t r Q n w)) atTop
      (fun z : Experiment ↦ (((poissonRoot (1 / t) z.1,poissonRoot (1 / r) z.2.1),z.2.2),
        gainLimit t r z)) (fun _ ↦ P) (experimentLaw t r) := by
  have hp := optimized_joint s ht hr (finite_law s ht hr)
  have hc : Continuous (fun x : Pair × Pair × V ↦
      (((x.1.1,x.2.1.1),x.2.2),x.1.2 + x.2.1.2)) := by fun_prop
  have h0 {E : Type} [NormedAddCommGroup E] :
      TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : E)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  have hj := (mle s ht hr hm h).1
  unfold JointLimit at hj
  dsimp only at hj
  have hf : TendstoInDistribution
      (fun n w ↦ ((report t r Q n w,fluctuation t r Q n w),oracleGain s ht hr n w)) atTop
      (fun z : Experiment ↦ (((poissonRoot (1 / t) z.1,poissonRoot (1 / r) z.2.1),z.2.2),
        powerGain t r z)) (fun _ ↦ P) (experimentLaw t r) := by
    refine limit_of_sub_tendstoInMeasure (hp.continuous_comp hc)
      (fun n ↦ (hj.forall_aemeasurable n).prodMk
        ((hp.continuous_comp hc).forall_aemeasurable n).snd)
      ?_
    have he := pair_small (pair_small (report_close s ht hr h)
      (asymptotic_linearity s ht hr hm h)) (h0 (E := ℝ))
    change TendstoInMeasure P (fun n w ↦
      ((report t r Q n w,fluctuation t r Q n w),oracleGain s ht hr n w) -
      ((roots s ht hr n w,normalizedScore s (influence t r) n w),oracleGain s ht hr n w))
      atTop (fun _ ↦ 0)
    simpa only [Prod.mk_sub_mk,sub_self] using he
  have hg : Continuous (fun x : (Pair × V) × ℝ ↦ (x.1,quadratic t r x.1.2 + x.2)) := by
    unfold quadratic
    fun_prop
  refine limit_of_sub_tendstoInMeasure (hf.continuous_comp hg)
    (fun n ↦ (hj.forall_aemeasurable n).prodMk (gain_measurable s t r hm n)) ?_
  have he := (mle s ht hr hm h).2
  unfold GainExpansion at he
  have hd : TendstoInMeasure P (fun n w ↦ gain s t r Q n w -
      (quadratic t r (fluctuation t r Q n w) + oracleGain s ht hr n w)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro δ hδ
    simpa only [gain, Metric.mem_ball, dist_zero_right, sub_zero, not_lt]
      using highProbability_iff.mp (he.eventually (Metric.ball_mem_nhds _ hδ))
  simpa only [Function.comp_apply,Prod.mk_sub_mk,sub_self] using
    pair_small (h0 (E := Pair × V)) hd

end Asymptotics.FKMLJoint
