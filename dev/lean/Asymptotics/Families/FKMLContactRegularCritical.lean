module

public import Asymptotics.Families.FKMLContactRegularFast
public import Asymptotics.Families.FKMLContactShapeNoise
public import Asymptotics.Families.FKMLContactShapeTransfer
import all Asymptotics.Families.FKMLTransitionCritical
import all Asymptotics.Families.FKMLTransitionFast
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global shape laws with a critical shape opposite a contact

Issue #142. The critical shape fluctuates on the square-root n log n
scale. The free contact shape is pinned at one.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Endpoint Asymptotics.FKMLCritical
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {Q : ℕ → Ω → Chart}

private theorem critical_error (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s (1/2) oppositeOnly Q) :
    TendstoInMeasure P (fun n w ↦ displacement true (trueParam 1 (1/2)) Q n w -
      reference (leftGaps (fromSide s true) (1/2) 1) n w) atTop (fun _ ↦ 0) := by
  let q := trueParam 1 (1/2)
  have ht : (orient true q).2.1 = 1/2 := rfl
  have hr : (orient true q).2.2 ∈ Icc (-1:ℝ) 1 := ⟨by norm_num [orient,q,trueParam],le_rfl⟩
  have ht' : (1/2:ℝ) ∈ Ico (1/2:ℝ) 1 := ⟨le_rfl,by norm_num⟩
  let D := fun n w ↦ -(residualAt (rightGaps s 1 (1/2)) n w (scaledShift true q Q n w) +
    scaledSum (fromSide s true) (FKMLCritical.noise (1/2) 1) (1/2) n w)
  apply displacement_error s true ht
  refine stationary_transfer ht hr (fromSide s true) (gaps s true q)
    (scaledShift true q Q) D (FKMLCritical.noise_meas (1/2) 1)
    (FKMLContact.noise_tight (fromSide s true) (t:=1/2) rfl) (shift_measurable true q hm) ?_ ?_
  · filter_upwards [opposite_control s ht' h one_pos] with w hw
    filter_upwards [hw] with n hn
    exact ⟨hn.1,add_neg_cancel _⟩
  intro k hpos R _
  filter_upwards [opposite_control s ht' h hpos] with w hw
  filter_upwards [hw] with n hn a ha _
  apply (le_abs_self _).trans
  rw [abs_mul, show |a| = 1 by rcases ha with rfl|rfl <;> norm_num, one_mul]
  unfold D
  rw [abs_neg]
  exact hn.2

theorem critical_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s (1/2) oppositeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ criticalRate n * ((Q n w).2.2 - 1/2)) atTop
      (fun z ↦ -z * (1/2)) (fun _ ↦ P) (gaussianReal 0 1) := by
  have ht : (1/2:ℝ) ∈ Icc (-1:ℝ) 1 := by constructor <;> norm_num
  have hme (n : ℕ) : AEMeasurable (displacement true (trueParam 1 (1/2)) Q n) P := by
    unfold displacement shift lower unit
    simp only [orient, ↓reduceIte]
    fun_prop
  have hp := limit_of_sub_tendstoInMeasure (reference_limit _
    (show (1:ℝ) ∈ Icc (-1) 1 from ⟨by norm_num,le_rfl⟩)) hme (critical_error s hm h)
  exact shape_of_shift (a := some 1) (b := none) s true (truth_mem ht oppositeOnly).1
    (by norm_num [orient,trueParam]) ⟨⟨rfl,rfl⟩,rfl,mem_univ _⟩ hm (asHeld s ht h) criticalRate hp

theorem critical_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s (1/2) oppositeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ criticalRate n * ((Q n w).2.1 - 1/2)) atTop
      (fun z ↦ -z * (1/2)) (fun _ ↦ P) (gaussianReal 0 1) :=
  critical_opposite_limit (orientedRight s) (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)

theorem critical_both_shapes_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s (1/2) bothShapes Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.1-1),criticalRate n*((Q n w).2.2-1/2))) atTop
      (fun z ↦ (0,-z * (1/2))) (fun _ ↦ P) (gaussianReal 0 1) :=
  both_shapes_of_opposite s (by constructor <;> norm_num) (R:=criticalRate) hm h
    (critical_opposite_limit s hm)

theorem critical_both_shapes_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s (1/2) bothShapes Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.2-1),criticalRate n*((Q n w).2.1-1/2))) atTop
      (fun z ↦ (0,-z * (1/2))) (fun _ ↦ P) (gaussianReal 0 1) :=
  right_both_shapes_of_opposite s (by constructor <;> norm_num) (R:=criticalRate) hm h
    (critical_opposite_right_limit s hm)

end Asymptotics.FKMLContact
