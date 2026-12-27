module

public import UnivariateML.Family.LomaxHeldCheck
public import UnivariateML.Family.Transfers
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conditional inverse Pareto rounding

The reciprocal Jacobian is constant in both parameters. The shared checker
works with exact reciprocals of the input words.

## Deviations

These checks cover finite words for one free parameter. They make no
claim about joint fits, overflow or finding a witness within budget.
-/

@[expose] public section
namespace UnivariateML.Transfer.InvPareto.Check
open Set Generic.Binary64 Generic.RationalExp Lomax.Check

variable {n m d s k : ℕ} {xs : Fin n → ℕ}

abbrev HeldScale := @Conditional.HeldRate n true
abbrev HeldShape := @Conditional.HeldShape n true

theorem HeldScale.certified {z : Fin n → Box} (h : HeldScale m d xs z s k) :
    (∀ i, finite (xs i)) ∧ finite s ∧ 0 < decode s ∧
    ∃ b, 0 < b ∧ IsMaxOn (fun a ↦ logLik (decode ∘ xs) a (decode s)) (Ioi 0) b ∧
      rounds b k ∧ ∀ a, 0 < a →
        IsMaxOn (fun u ↦ logLik (decode ∘ xs) u (decode s)) (Ioi 0) a → a = b := by
  simp only [IsMaxOn, IsMaxFilter, Filter.eventually_principal, logLik_transfer,
    add_le_add_iff_right]
  exact Conditional.HeldRate.certified true h

theorem HeldShape.certified (h : HeldShape xs s k) :
    (∀ i, finite (xs i)) ∧ finite k ∧ 0 < decode k ∧
    ∃ b, 0 < b ∧ IsMaxOn (logLik (decode ∘ xs) (decode k)) (Ioi 0) b ∧
      rounds b s ∧ ∀ a, 0 < a →
        IsMaxOn (logLik (decode ∘ xs) (decode k)) (Ioi 0) a → a = b := by
  simp only [IsMaxOn, IsMaxFilter, Filter.eventually_principal, logLik_transfer,
    add_le_add_iff_right]
  exact Conditional.HeldShape.certified true h

end UnivariateML.Transfer.InvPareto.Check
