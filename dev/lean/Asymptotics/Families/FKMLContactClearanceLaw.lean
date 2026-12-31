module

public import Asymptotics.Families.FKMLContactSharpClearance
public import Asymptotics.Families.FKMLCanonical
import Asymptotics.Families.FKMLTransitionRight
import Mathlib.Tactic

set_option linter.style.header false

/-! # Moving contact clearance for physical FKML fits

Issue #165. Distances are in units of the true scale and the orientation
puts the contact first. The rate transfer includes the pinned event.

## Deviations
A single free contact with location or scale free. The output joins a
high-probability equivalence to an upper bound in probability. Applying
a specific rate requires tightness of the shape at that rate.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLUnits
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

def ClearanceLaw (t : ℝ) (Q : ℕ → Ω → Chart) :=
  let D := fun n w ↦ sampleMin (leftGaps s 1 t) n w - edge (Q n w)
  (∀ᶠ i in highProbability P, 0 ≤ D i.1 i.2 ∧ (D i.1 i.2 = 0 ↔ (Q i.1 i.2).2.1 = 1)) ∧
  BoundedInProbability P (fun n w ↦ (n : ℝ) * D n w / (1 - (Q n w).2.1))

omit [IsProbabilityMeasure P] in
private theorem transfer_tight {X Y : ℕ → Ω → ℝ} (hx : BoundedInProbability P X)
    (he : ∀ᶠ i in highProbability P, X i.1 i.2 = Y i.1 i.2) : BoundedInProbability P Y := by
  intro η hη
  have h₂ := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := hx _ h₂
  refine ⟨R,hR,?_⟩
  filter_upwards [hr,(highProbability_iff.mp he).eventually_lt_const h₂] with n hn hu
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hu).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases heq : X n w = Y n w
  · exact Or.inl (show R < ‖X n w‖ from heq.symm ▸ (show R < ‖Y n w‖ from hw))
  exact Or.inr heq

omit [IsProbabilityMeasure P] in
/-- Any tight shape rate b gives the tight clearance rate nb. -/
theorem ClearanceLaw.scaled (h : ClearanceLaw s t Q) {b : ℕ → ℝ}
    (hb : BoundedInProbability P (fun n w ↦ b n * (1 - (Q n w).2.1))) :
    BoundedInProbability P (fun n w ↦ b n * n *
      (sampleMin (leftGaps s 1 t) n w - edge (Q n w))) := by
  let D := fun n w ↦ sampleMin (leftGaps s 1 t) n w - edge (Q n w)
  let X := fun n w ↦ b n * (1 - (Q n w).2.1)
  let Y := fun (n : ℕ) w ↦ (n : ℝ) * D n w / (1 - (Q n w).2.1)
  apply transfer_tight (X := fun n w ↦ X n w * Y n w)
  · intro η hη
    have h₂ := ENNReal.half_pos hη.ne'
    obtain ⟨R,hR,hr⟩ := hb _ h₂
    obtain ⟨M,hM,hm⟩ := h.2 _ h₂
    refine ⟨R * M,by positivity,?_⟩
    filter_upwards [hr,hm] with n hn hu
    refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
      ((ENNReal.add_lt_add hn hu).trans_le (ENNReal.add_halves η).le)
    intro w hw
    by_cases h₁ : R < ‖X n w‖
    · exact Or.inl h₁
    refine Or.inr (show M < ‖Y n w‖ from lt_of_not_ge fun h₂ ↦ ?_)
    apply not_le_of_gt (show R * M < ‖X n w * Y n w‖ from hw)
    rw [norm_mul]
    exact mul_le_mul (not_lt.mp h₁) h₂ (norm_nonneg _) hR
  filter_upwards [h.1] with i hi
  change X i.1 i.2 * Y i.1 i.2 = b i.1 * i.1 * D i.1 i.2
  unfold X Y
  by_cases ha : (Q i.1 i.2).2.1 = 1
  · rw [show D i.1 i.2 = 0 from hi.2.mpr ha]
    simp
  rw [mul_assoc, mul_div_cancel₀ _ (sub_ne_zero.mpr (Ne.symm ha)), mul_assoc]

private theorem complete_clearance (ht : t ∈ Ico (-1 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : Completion P (GlobalFit s t f) Q) (hf : f.fast = true)
    (hu : f.loc = true ∨ f.scale = true) : ClearanceLaw s t Q := by
  obtain ⟨M,hM,hw,he⟩ := h
  have hEq : ∀ᶠ i in highProbability P, M i.1 i.2 = Q i.1 i.2 :=
    highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro))
      (fun n ↦ nullMeasurableSet_eq_fun (hM n) (hm n))
      (he.mono fun _ hw ↦ hw.mono fun _ hh _ ↦ hh)
  constructor
  · filter_upwards [pin_iff s ht hM hw hf hu,free_rate s ht hM hw hf hu,hEq] with i hi hg he'
    rw [← he']
    exact ⟨hg.1,hi⟩
  apply transfer_tight (sharp_clearance s ht hM hw hf)
  filter_upwards [hEq] with i hi
  rw [hi]

variable {m σ : ℝ}

theorem left_clearance {hp : ((m, σ), 1, t) ∈ domain} (ht : t ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp false f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    ClearanceLaw s t (standardized 1 ((m, σ), 1, t) Q) :=
  complete_clearance s ht (measurable_standardized _ _ hm) (contact_left s hm h) hf hu

theorem right_clearance {hp : ((m, σ), t, 1) ∈ domain} (ht : t ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : FKMLMixed.MultiFit s hp true f Q)
    (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    ClearanceLaw (orientedRight s) t
      (FKMLTransition.reflected (standardized 1 ((m, σ), t, 1) Q)) := by
  refine complete_clearance (orientedRight s) ht
    (FKMLTransition.reflected_measurable (measurable_standardized _ _ hm)) ?_ hf hu
  obtain ⟨M,hM,hw,he⟩ := contact_right s hm h
  refine ⟨FKMLTransition.reflected M,FKMLTransition.reflected_measurable hM,
    (right_iff s).mp hw,?_⟩
  filter_upwards [he] with w hw
  filter_upwards [hw] with n hn
  exact congrArg FKMLTransition.reflectChart hn

end Asymptotics.FKMLContact
