module

public import Asymptotics.Families.FKMLContactShapePair
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint shape limits from a single opposite-shape law

## Deviations
Issue #142. These transfer lemmas take the opposite-shape-only law as
input. The contact shape is always reported first.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {P' : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure P']
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Icc (-1:ℝ) 1)
    {Q : ℕ → Ω → Chart} {R : ℕ → ℝ} {Y : Ω' → ℝ}

include hr in
theorem both_shapes_of_opposite (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r bothShapes Q)
    (ho : GlobalFit s r ⟨false,false,false,true⟩ Q →
      TendstoInDistribution (fun n w ↦ R n * ((Q n w).2.2-r)) atTop Y (fun _ ↦ P) P') :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.1-1), R n * ((Q n w).2.2-r)))
      atTop (fun z ↦ (0,Y z)) (fun _ ↦ P) P' := by
  have hf := reduce_both_shapes s hr h
  have ha (n : ℕ) : AEMeasurable (fun w ↦ (n:ℝ)*((Q n w).2.1-1)) P :=
    aemeasurable_const.mul ((hm n).snd.fst.sub aemeasurable_const)
  have hz : TendstoInMeasure P (fun (n : ℕ) w ↦ (n:ℝ)*((Q n w).2.1-1)) atTop (fun _ ↦ 0) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (ha n).aestronglyMeasurable)
    filter_upwards [hf] with w hw
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 3] with n hn
    simp [(hw n hn).1.2.2.2.1 rfl]
  exact (ho hf).continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun p : ℝ × ℝ ↦ (p.2,p.1)) by fun_prop) hz ha

include hr in
theorem right_both_shapes_of_opposite (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r bothShapes Q)
    (ho : RightFit s r ⟨false,false,false,true⟩ Q →
      TendstoInDistribution (fun n w ↦ R n * ((Q n w).2.1-r)) atTop Y (fun _ ↦ P) P') :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.2-1), R n * ((Q n w).2.1-r)))
      atTop (fun z ↦ (0,Y z)) (fun _ ↦ P) P' :=
  both_shapes_of_opposite (orientedRight s) hr (R:=R) (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h) (fun hh ↦ ho ((right_iff s).mpr hh))

end Asymptotics.FKMLContact
