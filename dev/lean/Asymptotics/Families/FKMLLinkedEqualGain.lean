module

public import Asymptotics.Families.FKMLLinkedBalance
public import Asymptotics.Families.FKMLLinkedCorrection
public import Asymptotics.Families.FKMLLinkedLR
import all Asymptotics.Families.FKMLLinkedLR
import all Asymptotics.Families.FKMLJointGainOracle
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Replacing the linked likelihood by the two canonical gains

At equal shapes both endpoints move on the same scale. Bound the two
corrections using the separate pole sums, even when neither score vanishes.

## Deviations
The joint displacement must be tight and both pole sums mild.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLHeld
namespace Asymptotics.FKMLLinked

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {t : ℝ}

theorem equal_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) {loc : Bool} {Q : ℕ → Ω → Chart}
    (h : Held s t t (restricted loc t t) Q) (hb : BoundedInProbability P (report t t Q))
    (hl : Mild (orientedLeft s) t (fun n w ↦ (toChart t t (Q n w)).1.1))
    (hr : Mild (orientedRight s) t (fun n w ↦ (toChart t t (Q n w)).1.2)) :
    Tendsto (fun i ↦ FKMLJoint.gain s t t Q i.1 i.2 -
      (objective t t (leftGaps s t t) i.1 i.2 (report t t Q i.1 i.2).1 +
        objective t t (rightGaps s t t) i.1 i.2 (report t t Q i.1 i.2).2))
      (highProbability P) (𝓝 0) := by
  let H := fun n w ↦ (toChart t t (Q n w)).1.1
  let K := fun n w ↦ (toChart t t (Q n w)).1.2
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0 : ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0 : ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2, sub_lt_self _ (hp j w).1⟩
  have hz : ∀ᶠ i in highProbability P,
      ∀ j < i.1, 0 < gap t t (1 - (orientedLeft s).obs j i.2) + 0 :=
    Eventually.of_forall fun i j _ ↦ by rw [add_zero]; exact Path.gap_pos' ht ht (hp' j i.2)
  have hz' : ∀ᶠ i in highProbability P,
      ∀ j < i.1, 0 < gap t t (1 - (orientedRight s).obs j i.2) + H i.1 i.2 := by
    filter_upwards [both_support s ht ht h] with i hi
    simpa only [orientedRight, H, sub_sub_cancel] using hi.1
  have hzero : BoundedInProbability P (fun (n : ℕ) (_ : Ω) ↦ (n : ℝ) ^ t * 0) := by
    intro ε hε
    exact ⟨0, le_rfl, Eventually.of_forall fun n ↦ by simp [hε]⟩
  obtain ⟨hH, hK⟩ := split_bound hb
  have hi := both_support s ht ht h
  have h₁ := correction (orientedLeft s) ht hp (H := H) (K := fun _ _ ↦ 0) hH hzero
    (hi.mono fun i hs j hj ↦ ⟨Path.gap_pos' ht ht (hp j i.2), hs.1 j hj⟩) hz hl
  have h₂ := correction (orientedRight s) ht hp' (H := K) (K := H) hK hH
    (hi.mono fun i hs j hj ↦ ⟨Path.gap_pos' ht ht (hp' j i.2), hs.2 j hj⟩) hz' hr
  have hh := h₁.add h₂
  rw [zero_add] at hh
  refine hh.congr' ?_
  filter_upwards [total_eq s ht ht h] with i he
  rw [he]
  exact (add_sub_cancel_right _ _).symm

end Asymptotics.FKMLLinked
