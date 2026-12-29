module

public import Asymptotics.Families.FKMLContactShapeTransfer
public import Asymptotics.Families.FKMLContactRegular
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint global shape laws with a contact and a regular shape, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2))
    {Q : ℕ → Ω → Chart}

include hr in
theorem regular_both_shapes_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s r bothShapes Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.1-1),√(n:ℝ)*((Q n w).2.2-r))) atTop
      (fun z ↦ (0,Regular.project r z)) (fun _ ↦ P) (gaussianReal 0 (Regular.info r).toNNReal) :=
  both_shapes_of_opposite s ⟨hr.1,by linarith [hr.2]⟩ (R:=fun n ↦ √(n:ℝ)) hm h
    (regular_opposite_limit s hr hm)

include hr in
theorem regular_both_shapes_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s r bothShapes Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.2-1),√(n:ℝ)*((Q n w).2.1-r))) atTop
      (fun z ↦ (0,Regular.project r z)) (fun _ ↦ P) (gaussianReal 0 (Regular.info r).toNNReal) :=
  right_both_shapes_of_opposite s ⟨hr.1,by linarith [hr.2]⟩ (R:=fun n ↦ √(n:ℝ)) hm h
    (regular_opposite_right_limit s hr hm)

end Asymptotics.FKMLContact
