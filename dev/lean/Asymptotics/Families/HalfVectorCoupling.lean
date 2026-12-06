module
public import Asymptotics.Families.HalfFaceJointLaw
public import Asymptotics.Families.HalfVectorFunctional
public import Mathlib.Analysis.InnerProductSpace.ProdL2
public import Asymptotics.Families.RateupJointFunctional
import all Asymptotics.Threshold.JumpJoint
import Mathlib.MeasureTheory.Measure.LevyConvergence

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.HalfVectorCoupling
open HalfFaceJointLaw (markedSum joint_limit)

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
  [CompleteSpace E] [SecondCountableTopology E]

section Functional
variable {T : Type*} [MetricSpace T] [CompactSpace T] [DecidableEq T]

noncomputable def samplePath (s : IIDSample P ν) (f : ℕ→ℝ→C(T,ℝ)) (n : ℕ) (w : Ω) :
    C(T,ℝ) := ∑ i : Fin n,f n (s.obs i w)

/-- Compact path coupling for a real bulk score. Marginal path convergence
is a separate obligation, but no joint finite-evaluation limit needs to
be supplied: it follows from the rare-window characteristic bound. -/
theorem functional_coupling {c D : ℝ} (edge : Edge.EdgeLaw ν c 1) (hD : 0<D)
    (s : IIDSample P ν) (f : ℕ→ℝ→C(T,ℝ)) (hf : ∀ n t,Measurable (fun x ↦ f n x t))
    (hz : ∀ (n : ℕ) (x : ℝ), D/(n:ℝ)<x → f n x=0)
    {S : ℝ→E} (hs : Measurable S) (hS : MemLp S 2 ν)
    (Q : ProbabilityMeasure C(T,ℝ)) (N : ProbabilityMeasure E)
    (hG : TendstoInDistribution (samplePath s f) atTop id (fun _ ↦ P) (Q : Measure C(T,ℝ)))
    (hY : TendstoInDistribution (normalizedScore s S) atTop id (fun _ ↦ P) (N : Measure E)) :
    TendstoInDistribution (fun n w ↦ (samplePath s f n w,normalizedScore s S n w)) atTop
      id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).prod (N : Measure E)) := by
  apply HalfVectorFunctional.joint_functional_limit _ _ Q N hG hY
  intro I a
  let F (n : ℕ) (x : ℝ) := ∑ t : I,a t*f n x t
  let g (p : C(T,ℝ)) := ∑ t : I,a t*p t
  have hg : Continuous g := continuous_finsetSum _ fun t _ ↦ (continuous_eval_const (t:T)).const_mul _
  have hm (n : ℕ) : Measurable (F n) :=
    Finset.measurable_sum _ fun t _ ↦ (hf n t).const_mul _
  have hzero (n : ℕ) (x : ℝ) (hx : D/(n:ℝ)<x) : F n x=0 := by simp [F,hz n x hx]
  have he (n : ℕ) (w : Ω) : markedSum s F n w=g (samplePath s f n w) := by
    unfold markedSum samplePath F g
    simp_rw [ContinuousMap.sum_apply,Finset.mul_sum]
    exact Finset.sum_comm
  have hQ : TendstoInDistribution (markedSum s F) atTop id (fun _ ↦ P) ((Q : Measure C(T,ℝ)).map g) := by
    have h := hG.continuous_comp hg
    refine ⟨fun n ↦ (h.forall_aemeasurable n).congr (ae_of_all _ fun w ↦ (he n w).symm), measurable_id.aemeasurable, ?_⟩
    have htarget : (⟨((Q:Measure C(T,ℝ)).map g).map id,inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨(Q : Measure C(T,ℝ)).map (g ∘ id),inferInstance⟩ := by apply Subtype.ext; simp
    rw [htarget]
    apply h.tendsto.congr
    intro n
    apply Subtype.ext
    exact Measure.map_congr (ae_of_all _ fun w ↦ (he n w).symm)
  let _ : IsProbabilityMeasure ((Q:Measure C(T,ℝ)).map g) := (Measure.isProbabilityMeasure_map_iff hg.measurable.aemeasurable).mpr inferInstance
  have h := joint_limit edge hD s F hm hzero hs hS hQ hY
  have hmap : (((Q : Measure C(T,ℝ)).prod (N : Measure E)).map
      (fun z : C(T,ℝ)×E ↦ (g z.1,z.2))) =
      ((Q : Measure C(T,ℝ)).map g).prod (N : Measure E) := by
    change ((Q : Measure C(T,ℝ)).prod (N : Measure E)).map (Prod.map g id)=_
    rw [← Measure.map_prod_map _ _ hg.measurable measurable_id,Measure.map_id]
  refine ⟨fun n ↦ (h.forall_aemeasurable n).congr (ae_of_all _ fun w ↦ ?_), (hg.measurable.comp measurable_fst |>.prodMk measurable_snd).aemeasurable, ?_⟩
  · exact congrArg (fun z : ℝ ↦ (z,normalizedScore s S n w)) (he n w)
  · have htarget : (⟨((Q : Measure C(T,ℝ)).prod (N : Measure E)).map (fun z : C(T,ℝ)×E ↦ (g z.1,z.2)),inferInstance⟩ : ProbabilityMeasure (ℝ×E))=
        ⟨(((Q : Measure C(T,ℝ)).map g).prod (N : Measure E)).map id,inferInstance⟩ := by
      apply Subtype.ext
      change ((Q : Measure C(T,ℝ)).prod (N : Measure E)).map (fun z : C(T,ℝ)×E ↦ (g z.1,z.2)) = (((Q : Measure C(T,ℝ)).map g).prod (N : Measure E)).map id
      rw [Measure.map_id]
      exact hmap
    rw [htarget]
    apply h.tendsto.congr'
    exact Eventually.of_forall fun n ↦ Subtype.ext (Measure.map_congr (ae_of_all _ fun w ↦
      congrArg (fun z : ℝ ↦ (z,normalizedScore s S n w)) (he n w)))
end Functional


#print axioms functional_coupling
end Asymptotics.HalfVectorCoupling
end
