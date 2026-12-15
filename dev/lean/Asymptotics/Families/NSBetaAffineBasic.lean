module

public import Asymptotics.Families.NSBetaJointLimit

set_option linter.style.header false

/-!
# Extended likelihood for a beta sample with two free endpoints

A trial interval must strictly contain every observation to have finite
log likelihood. The parameter vector consists of the two endpoints.

## Deviations

The observations use the standard logistic chart and both shapes are
held. The formula assigns zero density at support contacts, as required
when both shapes exceed one.
-/

@[expose] public section

open Set Real
namespace Asymptotics.NSBetaBoth
open NSBetaJoint

local notation "F" => EuclideanSpace ℝ (Fin 2)

noncomputable def criterion (a b y : ℝ) (z : F) :=
  fitLog y !₂[z 0, z 1, a, b]

theorem criterion_eq (a b y : ℝ) (z : F) :
    criterion a b y z = if z 0 < sigmoid y ∧ sigmoid y < z 1 then
      (kernel (sigmoid y) !₂[z 0, z 1, a, b] : EReal) else ⊥ := by
  rw [criterion, fitLog_feasible]
  rfl

theorem sum_eq (a b : ℝ) {n : ℕ} (y : Fin n → ℝ) (z : F) :
    (∑ i, criterion a b (y i) z) = if ∀ i, z 0 < sigmoid (y i) ∧ sigmoid (y i) < z 1 then
      ((∑ i, kernel (sigmoid (y i)) !₂[z 0, z 1, a, b] : ℝ) : EReal) else ⊥ := by
  split_ifs with h
  · rw [Frechet.coe_sum_ereal]
    exact Finset.sum_congr rfl fun i _ ↦ by rw [criterion_eq, ite_eq_left (h i)]
  · obtain ⟨i,hi⟩ := not_forall.mp h
    rw [← Finset.add_sum_erase _ _ (Finset.mem_univ i), criterion_eq, ite_eq_right hi,
      EReal.bot_add]

end Asymptotics.NSBetaBoth
end
