module

public import Asymptotics.Families.FKMLContactRegularCompare
public import Asymptotics.Families.FKMLContactReflect
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global FKML law for a regular shape opposite a held contact

Issue #142. Either orientation is allowed. At the lower shape bound
the score divided by information is projected onto the nonnegative ray.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2))
    {Q : ℕ → Ω → Chart}

include hr in
theorem regular_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s r oppositeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ √(n:ℝ) * ((Q n w).2.2 - r)) atTop
      (Regular.project r) (fun _ ↦ P) (gaussianReal 0 (Regular.info r).toNNReal) := by
  have hS : Measurable (rightScore 1 r) :=
    (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have hl := (centered_clt s hS (rightScore_memLp_closed le_rfl hr.2)
    (rightScore_contact_mean hr.2)).continuous_comp (Regular.continuous_project r)
  let X (n : ℕ) (w : Ω) := √(n:ℝ) * ((Q n w).2.2 - r)
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const)
  refine limit_of_sub_tendstoInMeasure hl hX ?_
  apply tendsto_of_relative_growth (rightScore_contact_pos hr.2) (boundedInProbability_of_limit hl)
  intro R hR ε he
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    have hY := hl.forall_aemeasurable n
    have hx := hX n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le hY.norm aemeasurable_const).compl.union
      (nullMeasurableSet_le (by fun_prop) (by fun_prop))
  filter_upwards [Regular.comparison s hr h hR he] with w hw
  filter_upwards [hw] with n hn _ hv
  rw [norm_eq_abs] at hv
  rw [norm_eq_abs,sq_abs,norm_eq_abs,sq_abs]
  exact hn hv

include hr in
theorem regular_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s r oppositeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ √(n:ℝ) * ((Q n w).2.1 - r)) atTop
      (Regular.project r) (fun _ ↦ P) (gaussianReal 0 (Regular.info r).toNNReal) :=
  regular_opposite_limit (orientedRight s) hr (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)

end Asymptotics.FKMLContact
