module

public import Asymptotics.Threshold.JumpJoint
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Threshold.Joint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two endpoint tests jointly with a finite-dimensional score

Mixed characteristic functions on upper quadrants determine the joint law.
Restricting to a quadrant and applying the finite-measure continuity argument
gives convergence on its product with each score continuity set.

## Deviations
This probability lemma requires convergence of mixed tests at all thresholds.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

omit [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E] [BorelSpace E] in
private theorem box_mass (M : Measure ((ℝ × ℝ) × E)) [IsProbabilityMeasure M]
    {a b c d : ℝ} (hab : a < b) (hcd : c < d) {B : Set E} (hB : MeasurableSet B) :
    M.real ((Ioc a b ×ˢ Ioc c d) ×ˢ B) =
      M.real ((Ioi a ×ˢ Ioi c) ×ˢ B) - M.real ((Ioi a ×ˢ Ioi d) ×ˢ B) -
        (M.real ((Ioi b ×ˢ Ioi c) ×ˢ B) - M.real ((Ioi b ×ˢ Ioi d) ×ˢ B)) := by
  have hs {A C : Set (ℝ × ℝ)} (h : C ⊆ A) (hc : MeasurableSet C) :
      M.real ((A \ C) ×ˢ B) = M.real (A ×ˢ B) - M.real (C ×ˢ B) := by
    rw [← measureReal_sdiff (prod_mono_left h) (hc.prod hB),prod_sdiff_prod,
      sdiff_self,prod_empty,empty_union]
  have hv (s : Set ℝ) (hm : MeasurableSet s) :
      M.real ((s ×ˢ Ioc c d) ×ˢ B) =
        M.real ((s ×ˢ Ioi c) ×ˢ B) - M.real ((s ×ˢ Ioi d) ×ˢ B) := by
    rw [← hs (prod_mono_right (Ioi_subset_Ioi hcd.le)) (hm.prod measurableSet_Ioi),
      prod_sdiff_prod,sdiff_self,empty_prod,union_empty,Ioi_sdiff_Ioi]
  rw [← hv _ measurableSet_Ioi,← hv _ measurableSet_Ioi,
    ← hs (prod_mono_left (Ioi_subset_Ioi hab.le)) (measurableSet_Ioi.prod measurableSet_Ioc),
    prod_sdiff_prod,sdiff_self,prod_empty,empty_union,Ioi_sdiff_Ioi]

theorem joint_of_quadrant_char {X : ℕ → Ω → ℝ × ℝ} {Y : ℕ → Ω → E}
    (hX : ∀ n, AEMeasurable (X n) P) (hY : ∀ n, AEMeasurable (Y n) P)
    {F : Measure (ℝ × ℝ)} [IsProbabilityMeasure F] {Q : Measure E} [IsProbabilityMeasure Q]
    (hmix : ∀ (a b : ℝ) (u : E), Tendsto
      (fun n ↦ ∫ ω in (X n ⁻¹' (Ioi a ×ˢ Ioi b)),
        Complex.exp ((↑⟪Y n ω, u⟫ : ℂ) * Complex.I) ∂P)
      atTop (𝓝 ((F.real (Ioi a ×ˢ Ioi b) : ℂ) * charFun Q u))) :
    TendstoInDistribution (fun n ω ↦ (X n ω,Y n ω)) atTop id (fun _ ↦ P) (F.prod Q) := by
  have hrect (a b : ℝ) (B : Set E) (hB : MeasurableSet B) (hn : Q (frontier B) = 0) :
      Tendsto (fun n ↦ P.real ((X n ⁻¹' (Ioi a ×ˢ Ioi b)) ∩ (Y n ⁻¹' B)))
        atTop (𝓝 (F.real (Ioi a ×ˢ Ioi b) * Q.real B)) := by
    let A := Ioi a ×ˢ Ioi b
    let f := A.indicator (fun _ ↦ (1:ℝ))
    have hf : Measurable f := measurable_const.indicator (measurableSet_Ioi.prod measurableSet_Ioi)
    have he (n : ℕ) : (f ∘ X n) ⁻¹' Ioi 0 = X n ⁻¹' A := by
      ext w
      by_cases h : X n w ∈ A <;> simp [f, h]
    rcases (measureReal_nonneg (μ := F) (s := A)).eq_or_lt with hz|hp
    · have ht := Complex.continuous_re.continuousAt.tendsto.comp (hmix a b 0)
      change 0 = F.real (Ioi a ×ˢ Ioi b) at hz
      rw [← hz,Complex.ofReal_zero,zero_mul] at ht
      have h : Tendsto (fun n ↦ P.real (X n ⁻¹' A)) atTop (𝓝 0) := by
        refine ht.congr fun n ↦ ?_
        simp only [Function.comp_apply,inner_zero_right,Complex.ofReal_zero,zero_mul,
          Complex.exp_zero,setIntegral_const,Complex.real_smul,mul_one,Complex.ofReal_re,
          A]
      rw [← hz,zero_mul]
      exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h
        (fun _ ↦ measureReal_nonneg) (fun _ ↦ measureReal_mono inter_subset_left)
    · have ht := mixed_char_rectangle (X := fun n ↦ f ∘ X n)
        (fun n ↦ hf.comp_aemeasurable (hX n)) hY 0 _ hp
        (fun u ↦ by simp only [he]; exact hmix a b u) B hB hn
      simp only [he] at ht
      exact ht
  let S := {s : Set ℝ | ∃ a b : ℝ, a < b ∧ Ioc a b = s}
  let T := {s : Set E | MeasurableSet s ∧ Q (frontier s) = 0}
  have hS : IsPiSystem S := isPiSystem_Ioc (id : ℝ → ℝ) id
  have hT : IsPiSystem T := by
    intro a ha b hb _
    refine ⟨ha.1.inter hb.1, measure_mono_null (frontier_inter_subset a b) ?_⟩
    exact measure_union_null (measure_mono_null inter_subset_left ha.2)
      (measure_mono_null inter_subset_right hb.2)
  have hXY n := (hX n).prodMk (hY n)
  refine ⟨hXY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure ((ℝ × ℝ) × E) :=
    ⟨P.map (fun ω ↦ (X n ω,Y n ω)), inferInstance⟩
  let q : ProbabilityMeasure ((ℝ × ℝ) × E) := ⟨F.prod Q, inferInstance⟩
  have hq : (⟨(F.prod Q).map id, inferInstance⟩ : ProbabilityMeasure ((ℝ × ℝ) × E)) = q :=
    Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  apply ((hS.prod hS).prod hT).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨_,⟨_,⟨a,b,_,rfl⟩,_,⟨c,d,_,rfl⟩,rfl⟩,_,⟨hB,_⟩,rfl⟩
    exact (measurableSet_Ioc.prod measurableSet_Ioc).prod hB
  · intro U hU x hx
    obtain ⟨v,hv,w,hw,hsub⟩ := mem_nhds_prod_iff.mp (hU.mem_nhds hx)
    obtain ⟨l,hl,r,hr,hs⟩ := mem_nhds_prod_iff.mp hv
    obtain ⟨a,b,hab,ha,hb⟩ := ioc_inside hl
    obtain ⟨c,d,hcd,hc,hd⟩ := ioc_inside hr
    obtain ⟨ε,hε,he⟩ := Metric.mem_nhds_iff.mp hw
    obtain ⟨δ,hδ,hn⟩ := exists_null_frontier_thickening Q {x.2} hε
    rw [Metric.thickening_singleton] at hn
    exact ⟨(Ioc a b ×ˢ Ioc c d) ×ˢ Metric.ball x.2 δ,
      ⟨_,⟨_,⟨a,b,hab,rfl⟩,_,⟨c,d,hcd,rfl⟩,rfl⟩,_,⟨Metric.isOpen_ball.measurableSet,hn⟩,rfl⟩,
      mem_nhds_prod_iff.mpr ⟨_,mem_nhds_prod_iff.mpr ⟨_,ha,_,hc,subset_rfl⟩,
        _,Metric.ball_mem_nhds _ hδ.1,subset_rfl⟩,
      (prod_mono ((prod_mono hb hd).trans hs)
        ((Metric.ball_subset_ball hδ.2.le).trans he)).trans hsub⟩
  · rintro _ ⟨_,⟨_,⟨a,b,hab,rfl⟩,_,⟨c,d,hcd,rfl⟩,rfl⟩,B,⟨hB,hn⟩,rfl⟩
    have hh (s t : ℝ) : Tendsto
        (fun n ↦ (μ n : Measure ((ℝ × ℝ) × E)).real ((Ioi s ×ˢ Ioi t) ×ˢ B))
        atTop (𝓝 ((F.prod Q).real ((Ioi s ×ˢ Ioi t) ×ˢ B))) := by
      rw [measureReal_prod_prod]
      refine (hrect s t B hB hn).congr fun n ↦ ?_
      exact (congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hXY n)
        ((measurableSet_Ioi.prod measurableSet_Ioi).prod hB))).symm
    have ht : Tendsto
        (fun n ↦ (μ n : Measure ((ℝ × ℝ) × E)).real ((Ioc a b ×ˢ Ioc c d) ×ˢ B))
        atTop (𝓝 ((q : Measure ((ℝ × ℝ) × E)).real ((Ioc a b ×ˢ Ioc c d) ×ˢ B))) := by
      simp only [box_mass _ hab hcd hB]
      exact ((hh a c).sub (hh a d)).sub ((hh b c).sub (hh b d))
    simpa only [ProbabilityMeasure.toNNReal_measureReal_eq_coeFn] using tendsto_real_toNNReal ht

end Asymptotics.Threshold
