module

public import UnivariateML.Family.AsymmetricTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing exponentially small corrections in the median gap

For equal shapes, an even split cancels the limiting responses. One
negative argument sufficiently closer to zero than every positive
argument suffices to dominate all positive-side corrections together.

## Deviations
This sufficient condition uses a rational upper bound on ratios of tail corrections.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Gap

open Real Generic.RationalExp

variable {n : ℕ}

def sign (b : Box) : ℚ := if 0 < b.lo then 1 else -1

def cost (b c : Box) : ℚ :=
  if 0 < b.lo then 2 / (1 + (1 + (b.lo + c.lo) / 4)^4) else 0

def Test (z : Fin n → Box) :=
  (∑ i, sign (z i)) = 0 ∧ ∃ j, (z j).hi ≤ 0 ∧
    (∀ i, 0 < (z i).lo → 0 ≤ (z i).lo + (z j).lo) ∧
    (∑ i, cost (z i) (z j)) ≤ 1

instance (z : Fin n → Box) : Decidable (Test z) := by unfold Test; infer_instance

theorem odd (A t : ℝ) : psi A A (-t) = -psi A A t := by
  have ht := exp_pos t
  rw [psi, psi, exp_neg]
  field_simp
  ring

private theorem ratio {v u g a : ℝ} (hv : 0 ≤ v) (hg : 0 ≤ g) (hu : v + g ≤ u)
    (ha : 0 < a) :
    a / (1 + exp u) ≤ a / (1 + exp v) * (2 / (1 + (1 + g / 4)^4)) := by
  have hv' := Real.one_le_exp_iff.mpr hv
  have hg' : 1 ≤ (1 + g / 4)^4 := one_le_pow₀ (by linarith)
  have h : (1 + g / 4)^4 ≤ exp g := by
    calc
      _ ≤ exp (g / 4)^4 := pow_le_pow_left₀ (by positivity)
        (by simpa [add_comm] using Real.add_one_le_exp (g / 4)) _
      _ = _ := by rw [← Real.exp_nat_mul]; norm_num; ring_nf
  have h' := (mul_le_mul_of_nonneg_left h (exp_pos v).le).trans
    ((exp_add v g).symm.le.trans (exp_le_exp.mpr hu))
  rw [div_mul_div_comm, div_le_div_iff₀ (by positivity) (by positivity)]
  have hd : (1 + exp v) * (1 + (1 + g / 4)^4) ≤ 2 * (1 + exp u) := by
    nlinarith [mul_nonneg (sub_nonneg.mpr hv') (sub_nonneg.mpr hg')]
  rw [mul_assoc a 2]
  exact mul_le_mul_of_nonneg_left hd ha.le

theorem nonneg {A : ℝ} {z : Fin n → Box} {t : Fin n → ℝ}
    (ha : 0 < A) (hz : ∀ i, (z i).Has (t i)) (h : Test z) :
    0 ≤ ∑ i, psi A A (t i) := by
  obtain ⟨balance, j, hj, gap, budget⟩ := h
  have tj := (hz j).2.trans (Rat.cast_nonpos.mpr hj)
  let d := (A + A) / (1 + exp (-t j))
  have hd : 0 ≤ d := by unfold d; positivity
  have bound (i : Fin n) :
      A * (sign (z i) : ℝ) + (if i = j then d else 0) -
        d * (cost (z i) (z j) : ℝ) ≤ psi A A (t i) := by
    by_cases hi : 0 < (z i).lo
    · have hi' := (Rat.cast_pos.mpr hi).trans_le (hz i).1
      have ne : i ≠ j := by rintro rfl; exact hi'.not_ge tj
      simp only [sign, cost, ite_eq_left hi, Rat.cast_one, mul_one, ite_eq_right ne,
        add_zero, psi]
      push_cast
      apply sub_le_sub_left
      exact ratio (neg_nonneg.mpr tj) (by exact_mod_cast gap i hi)
        (by linarith [(hz i).1, (hz j).1]) (add_pos ha ha)
    · simp only [sign, cost, ite_eq_right hi, Rat.cast_neg, Rat.cast_one, Rat.cast_zero]
      rw [show psi A A (t i) = -psi A A (-t i) by rw [odd, neg_neg], psi]
      split
      · rename_i eq
        subst i
        unfold d
        linarith
      · have hp : 0 ≤ (A + A) / (1 + exp (-t i)) := by positivity
        linarith
  have zero : (∑ i, (sign (z i) : ℝ)) = 0 := by exact_mod_cast balance
  have lim : (∑ i, (cost (z i) (z j) : ℝ)) ≤ 1 := by exact_mod_cast budget
  refine le_trans ?_ (Finset.sum_le_sum fun i _ ↦ bound i)
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, zero,
    mul_zero, zero_add, Finset.sum_ite_eq', Finset.mem_univ, ↓reduceIte]
  linarith [mul_le_mul_of_nonneg_left lim hd]

end UnivariateML.AsymmetricLogistic.Gap
