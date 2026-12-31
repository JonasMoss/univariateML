module

public import Asymptotics.Families.FKMLPhysicalFit
public import Asymptotics.Families.FKMLDoubleGlobal
public import Asymptotics.Families.FKMLTransitionOneRatio
public import Asymptotics.Families.FKMLContactReflect
import Mathlib.Tactic

set_option linter.style.header false

/-! # From physical fits to the CC, CF and single-contact experiments

Issue #142. The Boolean argument of `MultiFit` is true when the shape
indexed by `fast` is on the right. That shape is fractional for CF and
is the contact shape for RE, CE and FE. CC indexes the left shape first.

## Deviations
None. The standardized sequence itself is only required to maximize
eventually. Its completion agrees with it eventually almost surely.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
namespace Asymptotics.FKMLUnits

local notation "c" => (1/2 : ℝ)
section
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {m σ t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

theorem double {hp : ((m, σ), c, c) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    Completion P (FKMLDouble.GlobalFit s f) (standardized c ((m, σ), c, c) Q) := by
  apply complete_standard s hp (show 0 < c by norm_num) hm h
    (x := gap c c) (S := FKMLDouble.heldSet f)
  · exact fun u ↦ (true_gap (by norm_num : 0 < c) c u).symm
  ext q
  simp only [FKMLDouble.heldSet, mem_ofPred_eq, mem_inter_iff, multiRegion, mem_preimage,
    multiHolds_iff, orient, Bool.false_eq_true, ↓reduceIte]

theorem transition {hp : ((m, σ), c, t) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp true f Q) :
    Completion P (FKMLTransition.GlobalFit s t f) (standardized c ((m, σ), c, t) Q) := by
  apply complete_standard s hp (show 0 < c by norm_num) hm h
    (x := gap c t) (S := FKMLTransition.holds t f)
  · exact fun u ↦ (true_gap (by norm_num : 0 < c) t u).symm
  ext q
  simp only [FKMLTransition.holds, mem_ofPred_eq, mem_inter_iff, multiRegion, mem_preimage,
    multiHolds_iff, orient, ↓reduceIte, neg_inj]
  tauto

theorem transition_right {hp : ((m, σ), t, c) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    Completion P (FKMLTransition.RightFit s t f) (standardized c ((m, σ), t, c) Q) := by
  apply complete_standard s hp (show 0 < c by norm_num) hm h
    (x := physical (FKMLTransition.rightTruth t)) (S := FKMLTransition.rightHolds t f)
  · exact fun _ ↦ rfl
  ext q
  simp only [FKMLTransition.rightHolds, mem_ofPred_eq, mem_inter_iff, multiRegion, mem_preimage,
    multiHolds_iff, orient, Bool.false_eq_true, ↓reduceIte]
  tauto

theorem contact_left {hp : ((m, σ), 1, t) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    Completion P (FKMLContact.GlobalFit s t f) (standardized 1 ((m, σ), 1, t) Q) := by
  apply complete_standard s hp one_pos hm h (x := gap 1 t) (S := FKMLContact.holds t f)
  · exact fun u ↦ (true_gap one_pos t u).symm
  ext q
  simp only [FKMLContact.holds, mem_ofPred_eq, mem_inter_iff, multiRegion, mem_preimage,
    multiHolds_iff, orient, Bool.false_eq_true, ↓reduceIte]

theorem contact_right {hp : ((m, σ), t, 1) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp true f Q) :
    Completion P (FKMLContact.RightFit s t f) (standardized 1 ((m, σ), t, 1) Q) := by
  apply complete_standard s hp one_pos hm h
    (x := physical (FKMLContact.rightTruth t)) (S := FKMLContact.rightHolds t f)
  · exact fun _ ↦ rfl
  ext q
  simp only [FKMLContact.rightHolds, mem_ofPred_eq, mem_inter_iff, multiRegion, mem_preimage,
    multiHolds_iff, orient, ↓reduceIte, neg_inj]

end

/-- Under reflection the signed location error changes sign and the two
shape errors exchange places. In original units the inverse length factor
is the true scale divided by the canonical scale. -/
def unreflect (z : Chart) : Chart := ((-z.1.1,z.1.2),z.2.2,z.2.1)

theorem errors_reflected (p : Chart) {k : ℝ} (hk : 0 < k) (r q : Chart) :
    lengths k⁻¹ (unreflect (errors (r.1,r.2.2,r.2.1)
      (FKMLTransition.reflectChart (units p k p))
      (FKMLTransition.reflectChart (units p k q)))) = errors r p q := by
  rw [← errors_units p hk r q]
  congr 1
  simp only [unreflect, errors, FKMLTransition.reflectChart, Prod.mk.injEq, and_true]
  ring

/-- Rewrite both orientations of a unit-scale contact report directly in
data units. A held contact shape uses the divisor one. -/
theorem contact_report {m σ : ℝ} (hσ : 0 < σ) (a b : ℝ) (q : Chart) (r : ℝ) :
    let z := standard 1 ((m, σ), a, b) q
    σ * (r * (z.1.1 - 1)) = r * (q.1.1 - m) ∧
    -σ * (r * (1 - z.1.1)) = r * (q.1.1 - m) ∧
    σ * (r * (z.1.2 - 1)) = r * (q.1.2 - σ) ∧
    -σ * (r * (1 - z.1.2)) = r * (q.1.2 - σ) ∧
    σ * (r * (z.1.1 - z.1.2 / q.2.1)) = r * ((q.1.1 - q.1.2 / q.2.1) - (m - σ)) ∧
    σ * (r * (2 - (z.1.1 + z.1.2 / q.2.2))) = r * ((m + σ) - (q.1.1 + q.1.2 / q.2.2)) ∧
    σ * (r * (z.1.1 - z.1.2)) = r * ((q.1.1 - q.1.2) - (m - σ)) ∧
    σ * (r * (2 - (z.1.1 + z.1.2))) = r * ((m + σ) - (q.1.1 + q.1.2)) := by
  have h := contact_errors (m := m) hσ a b r q
  refine ⟨h.1, ?_, h.2.1, ?_, ?_, ?_, ?_, ?_⟩
  · rw [← h.1]
    ring
  · rw [← h.2.1]
    ring
  · rw [mul_left_comm, ← (contact_displacement (m := m) hσ b q).1]
    rfl
  · rw [mul_left_comm, ← (contact_displacement (m := m) hσ a q).2]
    rfl
  · simp only [standard, units, change]
    field_simp
    ring
  simp only [standard, units, change]
  field_simp
  ring

theorem standard_shapes (p q : Chart) : (standard 1 p q).2 = q.2 := rfl

end Asymptotics.FKMLUnits
