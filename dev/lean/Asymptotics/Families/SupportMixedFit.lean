module

public import Asymptotics.Families.SupportMixed
public import Asymptotics.Basic.Argmax
public import Asymptotics.Families.LocalRootCommon
public import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.SupportMixedFit

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

/-- A deterministic local comparison on a product of two oracle-centered
balls. The likelihood can be nonconcave globally. The condition is only
a uniform error on these feasible balls in scaled coordinates. -/
theorem compact_product_max {L : ℝ × E → ℝ} {f : ℝ → ℝ} {g : E → ℝ}
    {x : ℝ} {y : E} {a b δ : ℝ} (ha : 0<a) (hb : 0<b) (hδ : 0≤δ)
    (hL : ContinuousOn L (Metric.closedBall x a ×ˢ Metric.closedBall y b))
    (hf : IsMaxOn f (Metric.closedBall x a) x)
    (hg : IsMaxOn g (Metric.closedBall y b) y)
    (hgapF : ∀ u, dist u x=a → f u+2*δ < f x)
    (hgapG : ∀ v, dist v y=b → g v+2*δ < g y)
    (herr : ∀ z∈Metric.closedBall x a ×ˢ Metric.closedBall y b,
      |L z-(f z.1+g z.2)|≤δ) :
    ∃ z : ℝ × E, z∈Metric.ball x a ×ˢ Metric.ball y b ∧
      IsMaxOn L (Metric.closedBall x a ×ˢ Metric.closedBall y b) z ∧ IsLocalMax L z := by
  let K := Metric.closedBall x a ×ˢ Metric.closedBall y b
  have hc : (x,y)∈K := ⟨Metric.mem_closedBall_self ha.le,Metric.mem_closedBall_self hb.le⟩
  obtain ⟨z,hz,hm⟩ := ((isCompact_closedBall x a).prod (isCompact_closedBall y b)).exists_isMaxOn
    ⟨(x,y),hc⟩ hL
  have h1 := abs_le.mp (herr z hz)
  have h2 := abs_le.mp (herr (x,y) hc)
  have hval : L (x,y) ≤ L z := hm hc
  change -δ ≤ L (x,y)-(f x+g y) ∧ L (x,y)-(f x+g y)≤δ at h2
  have hzf : f z.1≤f x := hf hz.1
  have hzg : g z.2≤g y := hg hz.2
  have hzi : z∈Metric.ball x a ×ˢ Metric.ball y b := by
    refine ⟨Metric.mem_ball.mpr ?_,Metric.mem_ball.mpr ?_⟩
    · by_contra! h
      have he : dist z.1 x=a := le_antisymm (Metric.mem_closedBall.mp hz.1) h
      linarith [hgapF _ he]
    · by_contra! h
      have he : dist z.2 y=b := le_antisymm (Metric.mem_closedBall.mp hz.2) h
      linarith [hgapG _ he]
  refine ⟨z,hzi,hm,hm.isLocalMax ?_⟩
  exact mem_of_superset ((Metric.isOpen_ball.prod Metric.isOpen_ball).mem_nhds hzi)
    (prod_mono Metric.ball_subset_closedBall Metric.ball_subset_closedBall)

/-- Pairwise Slutsky transfer of the oracle law. The comparison errors
are in the respective scaled coordinates, not at a common rate. -/
theorem product_error_negligible {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {a : ℕ → Ω → ℝ} {b : ℕ → Ω → E}
    (ha : TendstoInMeasure P a atTop (fun _ ↦ 0))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n w ↦ (a n w,b n w)) atTop (fun _ ↦ (0,0)) := by
  rw [tendstoInMeasure_iff_norm] at ha hb ⊢
  intro ε hε
  have ht := (ha ε hε).add (hb ε hε)
  simp only [sub_zero,add_zero] at ht
  have hz : ((0,0):ℝ × E) = 0 := rfl
  simp only [hz,sub_zero,Prod.norm_def]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  have he : {ω | ε ≤ max ‖a n ω‖ ‖b n ω‖} =
      {ω | ε ≤ ‖a n ω‖} ∪ {ω | ε ≤ ‖b n ω‖} := by
    ext ω
    simp [le_max_iff]
  rw [he]
  exact measure_union_le _ _

theorem transfer_joint_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {a x : ℕ → Ω → ℝ} {b y : ℕ → Ω → E}
    {Q : Measure ℝ} [IsProbabilityMeasure Q] {R : Measure E} [IsProbabilityMeasure R]
    (horacle : TendstoInDistribution (fun n w ↦ (a n w,b n w)) atTop id (fun _ ↦ P) (Q.prod R))
    (hx : ∀ n, AEMeasurable (x n) P) (hy : ∀ n, AEMeasurable (y n) P)
    (he : TendstoInMeasure P (fun n w ↦ x n w-a n w) atTop (fun _ ↦ 0))
    (hn : TendstoInMeasure P (fun n w ↦ y n w-b n w) atTop (fun _ ↦ 0)) :
    TendstoInDistribution (fun n w ↦ (x n w,y n w)) atTop id (fun _ ↦ P) (Q.prod R) := by
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ horacle
  · exact product_error_negligible he hn
  · exact fun n ↦ (hx n).prodMk (hy n)

/-- Continuous, or almost-everywhere continuous, reporting maps preserve
the established joint limit. This uses the vendored continuous mapping
theorem, not separate marginal delta methods. -/
theorem report_joint_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {R : Measure E} [IsProbabilityMeasure R]
    {x : ℕ → Ω → ℝ × E}
    (h : TendstoInDistribution x atTop id (fun _ ↦ P) (Q.prod R))
    {Z : Type*} [TopologicalSpace Z] [MeasurableSpace Z] [OpensMeasurableSpace Z]
    (g : ℝ × E → Z) (hg : Measurable g)
    (hc : ∀ᵐ z ∂(Q.prod R), ContinuousAt g z) :
    TendstoInDistribution (fun n ↦ g ∘ x n) atTop g (fun _ ↦ P) (Q.prod R) := by
  exact h.comp_of_ae_continuousAt hg (by simpa only [Measure.map_id] using hc)

end Asymptotics.SupportMixedFit
