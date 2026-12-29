module

public import Asymptotics.Families.FKMLContactShapeOrder
public import Asymptotics.Families.FKMLContactReflect
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact selection of the contact shape with all other coordinates held

Issue #142. The finite-sample result holds for every nonempty sample
of interior quantiles. Both orientations include opposite shape −1.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def shapeOnly : Free := ⟨false,false,true,false⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)
    {Q : ℕ → Ω → Chart}

include hr in
theorem shape_only_unique {n : ℕ} (hn : 0 < n) {w : Ω} {z : Chart}
    (hz : z ∈ holds r shapeOnly) (hm : IsMaxOn (logTotal s r n w) (holds r shapeOnly) z) :
    z = trueParam 1 r := by
  have hq := truth_mem (show r ∈ Icc (-1:ℝ) 1 from ⟨hr.1,hr.2.le⟩) shapeOnly
  have he : z.1 = (trueParam 1 r).1 := Prod.ext (hz.2.1 rfl) (hz.2.2.1 rfl)
  have hb : z.2.2 = (trueParam 1 r).2.2 := hz.2.2.2.2 rfl
  rcases hz.1.2.1.2.eq_or_lt with ha|ha
  · exact Prod.ext he (Prod.ext ha hb)
  have h := contact_shape_total_lt hn (fun i ↦ inside (s.obs i w))
    (fun _ _ ↦ inside_mem _) hq.1 hz.1 rfl hr.2 he hb ha
  simp only [true_gap (by norm_num : (0:ℝ) < 1)] at h
  exact absurd (hm hq) (not_le.mpr h)

include hr in
theorem shape_only_exact (h : GlobalFit s r shapeOnly Q) :
    ∀ᵐ w ∂P, ∀ n ≥ 3, Q n w = trueParam 1 r := by
  filter_upwards [h] with w hw n hn
  exact shape_only_unique s hr (by omega) (hw n hn).1 (hw n hn).2

include hr in
theorem right_shape_only_exact (h : RightFit s r shapeOnly Q) :
    ∀ᵐ w ∂P, ∀ n ≥ 3, Q n w = rightTruth r := by
  filter_upwards [shape_only_exact (orientedRight s) hr ((right_iff s).mp h)] with w hw n hn
  have he := congrArg FKMLTransition.reflectChart (hw n hn)
  rw [FKMLTransition.reflected,FKMLTransition.mirror_twice] at he
  norm_num [FKMLTransition.reflectChart,trueParam,rightTruth] at he ⊢
  exact he

variable [IsProbabilityMeasure P]

include hr in
theorem shape_only_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r shapeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*((Q n w).2.1-1)) atTop
      (fun _ : Ω ↦ (0:ℝ)) (fun _ ↦ P) P := by
  have ha (n : ℕ) : AEMeasurable (fun w ↦ (n:ℝ)*((Q n w).2.1-1)) P :=
    aemeasurable_const.mul ((hm n).snd.fst.sub aemeasurable_const)
  apply TendstoInMeasure.tendstoInDistribution _ ha
  apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (ha n).aestronglyMeasurable)
  filter_upwards [shape_only_exact s hr h] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 3] with n hn
  simp [hw n hn,trueParam]

include hr in
theorem right_shape_only_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r shapeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*((Q n w).2.2-1)) atTop
      (fun _ : Ω ↦ (0:ℝ)) (fun _ ↦ P) P :=
  shape_only_limit (orientedRight s) hr (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)

end Asymptotics.FKMLContact
