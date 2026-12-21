module

public import UnivariateML.Family.LogisticRoot
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact pairings for logistic and log-logistic data

An involution pairs observations about a center. Fixed points may occur
at the center. A common positive pair product induces the same reflection
on the log sample.

## Deviations
These are sufficient tests for a zero location score. The witness supplies
the pairing. Sample validity and the precision score are checked separately.
-/

@[expose] public section

namespace UnivariateML.Logistic.Sym

open Real

variable {n : ℕ}

private theorem psi_neg (t : ℝ) : psi (-t) = -psi t := by
  have ht := exp_pos t
  rw [psi, psi, exp_neg]
  field_simp
  ring

/-- Opposite centered observations contribute opposite location scores for every precision. -/
theorem reflection {x : Fin n → ℝ} {c : ℝ} {f : Fin n → Fin n}
    (hf : ∀ i, f (f i) = i) (hx : ∀ i, x i + x (f i) = 2 * c) (k : ℝ) :
    loc x c k = 0 := by
  let e : Equiv.Perm (Fin n) := ⟨f, f, hf, hf⟩
  let g := fun i ↦ psi (k * (x i - c))
  have h (i : Fin n) : g (e i) = -g i := by
    change psi (k * (x (f i) - c)) = -psi (k * (x i - c))
    rw [show x (f i) - c = -(x i - c) by linarith [hx i], mul_neg, psi_neg]
  have he := Equiv.sum_comp e g
  simp_rw [h, Finset.sum_neg_distrib] at he
  change (∑ i, g i) = 0
  linarith

/-- Each pair sums to twice the proposed center. -/
def Add (x : Fin n → ℚ) (r : Fin n → Fin n) (c : ℚ) :=
  ∀ i, r (r i) = i ∧ x i + x (r i) = 2 * c

instance (x : Fin n → ℚ) (r : Fin n → Fin n) (c : ℚ) : Decidable (Add x r c) := by
  unfold Add
  infer_instance

/-- Each pair has the same product, including any unpaired central square. -/
def Mul (x : Fin n → ℚ) (r : Fin n → Fin n) (q : ℚ) :=
  ∀ i, r (r i) = i ∧ x i * x (r i) = q

instance (x : Fin n → ℚ) (r : Fin n → Fin n) (q : ℚ) : Decidable (Mul x r q) := by
  unfold Mul
  infer_instance

theorem add_correct {x : Fin n → ℚ} {r : Fin n → Fin n} {c : ℚ}
    (h : Add x r c) (k : ℝ) : loc (fun i ↦ (x i : ℝ)) c k = 0 := by
  apply reflection (f := r) (fun i ↦ (h i).1) _ k
  intro i
  exact_mod_cast (h i).2

theorem mul_correct {x : Fin n → ℚ} {r : Fin n → Fin n} {q : ℚ}
    (hx : ∀ i, 0 < x i) (h : Mul x r q) (k : ℝ) :
    loc (fun i ↦ log (x i : ℝ)) (log q / 2) k = 0 := by
  apply reflection (f := r) (fun i ↦ (h i).1) _ k
  intro i
  have hp (j : Fin n) : 0 < (x j : ℝ) := Rat.cast_pos.mpr (hx j)
  rw [← log_mul (hp i).ne' (hp (r i)).ne', ← Rat.cast_mul, (h i).2]
  ring

end UnivariateML.Logistic.Sym
