module

public import Asymptotics.Families.EdgeLineGraph

set_option linter.style.header false

/-! # Closed likelihood comparisons on approximate tangent lines

Project the compact competitor coordinate out of the comparison graph.
The tolerance can then travel with the likelihood field in a weak limit.

## Deviations

These are necessary conditions on a compact window.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge


variable {B δ : ℝ}

local notation "T" => BoundTrial B δ
local notation "W" => (BoundField B δ × ℝ) × (T × unitInterval)

private theorem project_line {P : W → T → Prop}
    (h : IsClosed {z : W × T | P z.1 z.2}) : IsClosed {z : W | ∃ j, P z j} := by
  convert! isClosedMap_fst_of_compactSpace _ h using 1
  ext z
  constructor
  · rintro ⟨t, ht⟩
    exact ⟨(z, t), ht, rfl⟩
  · rintro ⟨⟨w, t⟩, ht, rfl⟩
    exact ⟨t, ht⟩

theorem lineGood_closed (v m : ℝ) (q : JointParam) (R C : ℝ) :
    IsClosed {z : W | LineGood v m q R C z.1.2 z.1.1 z.2.1 z.2.2} := by
  have hr : Continuous (fun z : W ↦ boundReg z.2.1 1) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).comp
      (boundReg_cont.comp continuous_snd.fst)
  have hk : Continuous (fun z : W ↦ z.2.2.val) := by fun_prop
  have he : Continuous (fun z : W × T ↦ z.1.1.1.2 z.1.2.1) :=
    continuous_eval.comp (continuous_fst.fst.fst.snd.prodMk continuous_fst.snd.fst)
  have hw : Continuous (fun z : W × T ↦ z.1.1.1.2 z.2) :=
    continuous_eval.comp (continuous_fst.fst.fst.snd.prodMk continuous_snd)
  unfold LineGood
  rw [ofPred_and, ofPred_and, ofPred_and, ofPred_or]
  refine (isClosed_le ((boundReg_cont.comp continuous_snd.fst).dist
    (hr.smul continuous_const)) continuous_fst.snd).inter
    (IsClosed.inter ?_ (IsClosed.inter ?_ (IsClosed.union ?_ ?_)))
  · rw [ofPred_forall]
    exact isClosed_iInter fun _ ↦ isClosed_le continuous_const hr
  · simp only [ofPred_forall]
    refine isClosed_iInter fun u ↦ isClosed_iInter fun _ ↦ isClosed_iInter fun _ ↦
      isClosed_iInter fun j ↦ project_line ?_
    rw [ofPred_and, ofPred_and]
    exact (isClosed_eq (boundEdge_cont.comp continuous_snd) continuous_const).inter
      ((isClosed_le ((boundReg_cont.comp continuous_snd).dist continuous_const)
        continuous_fst.fst.snd).inter (isClosed_le hw he))
  · rw [ofPred_and, ofPred_and]
    exact (isClosed_eq hk continuous_const).inter ((isClosed_eq continuous_const
      continuous_const).inter (isClosed_eq hr continuous_const))
  · rw [ofPred_and]
    simp only [ofPred_forall]
    refine (isClosed_eq hk continuous_const).inter (isClosed_iInter fun _ ↦
      isClosed_iInter fun u ↦ isClosed_iInter fun _ ↦ project_line ?_)
    rw [ofPred_and, ofPred_and]
    exact (isClosed_eq (boundEdge_cont.comp continuous_snd)
      (boundEdge_cont.comp continuous_fst.snd.fst)).inter
      ((isClosed_le ((boundReg_cont.comp continuous_snd).dist
        (((hr.comp continuous_fst).add continuous_const).smul continuous_const))
        continuous_fst.fst.snd).inter (isClosed_le (he.sub continuous_const) hw))

end Asymptotics.ThinEdge
