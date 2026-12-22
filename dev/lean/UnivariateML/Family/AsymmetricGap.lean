module

public import UnivariateML.Family.AsymmetricTail
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing exponentially small corrections in the median gap

At an exact quantile split the limiting responses cancel. Count all
negative corrections near enough to cover the positive side.

## Deviations
This sufficient condition uses a rational upper bound on ratios of tail corrections.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Gap

open Real Generic.RationalExp

variable {n : ℕ}

def limit (A B : ℚ) (b : Box) := if 0 < b.lo then A else -B

def credit (b c : Box) : ℚ := if b.lo ≤ 0 ∧ c.lo ≤ b.lo then 1 else 0

-- Unequal endpoint counts can move the nearest argument to either
-- side of the reference distance. Reduction by two includes the log
-- count correction for a 3:1 split, which exceeds one.
def close (v g : ℚ) := 100 ≤ v ∧ 1/10 ≤ |g| ∧ |g| ≤ 2

instance (v g : ℚ) : Decidable (close v g) := by unfold close; infer_instance

def factor (v g : ℚ) :=
  if close v g then (1 + 1/10^26) * (bounds 2 28 (-g)).hi
  else 2 / (1 + (1 + g / 4)^4)

def cost (b c : Box) : ℚ :=
  if 0 < b.lo then factor (-c.lo) (b.lo + c.lo) else 0

def Test (A B : ℚ) (z : Fin n → Box) :=
  (∑ i, limit A B (z i)) = 0 ∧ ∃ j, (z j).hi ≤ 0 ∧
    (∀ i, 0 < (z i).lo →
      0 ≤ (z i).lo + (z j).lo ∨ close (-(z j).lo) ((z i).lo + (z j).lo)) ∧
    (∑ i, cost (z i) (z j)) ≤ ∑ i, credit (z i) (z j)

instance (A B : ℚ) (z : Fin n → Box) : Decidable (Test A B z) := by unfold Test; infer_instance

theorem reflect (A B t : ℝ) : psi B A (-t) = -psi A B t := by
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

private theorem factor_bound {v g : ℚ} {u a : ℝ} (hv : 0 ≤ (v : ℝ))
    (hg : 0 ≤ g ∨ close v g) (hu : (v : ℝ) + g ≤ u) (ha : 0 < a) :
    a / (1 + exp u) ≤ a / (1 + exp v) * (factor v g : ℝ) := by
  unfold factor
  split
  · rename_i h
    have large : (10 : ℝ)^26 ≤ exp v := by
      calc
        _ ≤ (2 : ℝ)^100 := by norm_num
        _ ≤ exp 1 ^ 100 := pow_le_pow_left₀ (by norm_num)
          (by linarith [Real.add_one_le_exp 1]) _
        _ ≤ _ := by
          rw [← Real.exp_nat_mul, exp_le_exp, mul_one]
          exact_mod_cast h.1
    have cover : Covers 2 28 (-g) := by
      refine ⟨by decide, by decide, ?_⟩
      norm_num [abs_div]
      linarith [h.2.2]
    have he := (bounds_correct cover).2
    rw [Rat.cast_neg] at he
    have axis : exp v ≤ exp u * ((bounds 2 28 (-g)).hi : ℝ) := by
      refine le_trans ?_ (mul_le_mul_of_nonneg_left he (exp_pos u).le)
      rw [← exp_add, exp_le_exp]
      linarith
    have margin : 1 + exp v ≤ (1 + 1/(10:ℝ)^26) * exp v := by linarith
    have pos := (exp_pos _).le.trans he
    push_cast
    rw [div_mul_eq_mul_div, div_le_div_iff₀ (by positivity) (by positivity)]
    calc
      _ ≤ a * ((1 + 1/(10:ℝ)^26) * ((1 + exp u) * (bounds 2 28 (-g)).hi)) :=
        mul_le_mul_of_nonneg_left (margin.trans (mul_le_mul_of_nonneg_left
          (axis.trans (mul_le_mul_of_nonneg_right (by linarith) pos)) (by positivity))) ha.le
      _ = _ := by ring
  · rename_i h
    push_cast
    exact ratio hv (Rat.cast_nonneg.mpr (hg.resolve_right h)) hu ha

theorem nonneg {A B : ℚ} {z : Fin n → Box} {t : Fin n → ℝ}
    (ha : 0 < A) (hb : 0 < B) (hz : ∀ i, (z i).Has (t i)) (h : Test A B z) :
    0 ≤ ∑ i, psi A B (t i) := by
  obtain ⟨balance, j, hj, gap, budget⟩ := h
  have tj := (hz j).1.trans ((hz j).2.trans (Rat.cast_nonpos.mpr hj))
  have pos := add_pos (Rat.cast_pos (K := ℝ) |>.mpr ha) (Rat.cast_pos.mpr hb)
  let d := ((A : ℝ) + B) / (1 + exp (-((z j).lo : ℝ)))
  have hd : 0 ≤ d := by unfold d; positivity
  have bound (i : Fin n) :
      (limit A B (z i) : ℝ) + d * (credit (z i) (z j) : ℝ) -
        d * (cost (z i) (z j) : ℝ) ≤ psi A B (t i) := by
    by_cases hi : 0 < (z i).lo
    · simp only [limit, credit, cost, ite_eq_left hi, hi.not_ge, false_and,
        ↓reduceIte, Rat.cast_zero, mul_zero, add_zero, psi]
      apply sub_le_sub_left
      have b := factor_bound (v := -(z j).lo) (u := t i)
        (by simpa using tj) (gap i hi) (by push_cast; linarith [(hz i).1]) pos
      simpa only [Rat.cast_neg] using b
    · simp only [limit, credit, cost, ite_eq_right hi, Rat.cast_neg, Rat.cast_zero]
      rw [show psi A B (t i) = -psi B A (-t i) by rw [reflect, neg_neg], psi, add_comm (B : ℝ)]
      split
      · rename_i h
        rw [Rat.cast_one, mul_one, mul_zero, sub_zero]
        have ht := (Rat.cast_le.mpr h.2).trans (hz i).1
        have he : d ≤ ((A : ℝ) + B) / (1 + exp (-t i)) :=
          div_le_div_of_nonneg_left pos.le (by positivity)
            (add_le_add_right (exp_le_exp.mpr (neg_le_neg ht)) _)
        linarith
      · rw [Rat.cast_zero]
        have hp : 0 ≤ ((A : ℝ) + B) / (1 + exp (-t i)) := by positivity
        linarith
  have zero : (∑ i, (limit A B (z i) : ℝ)) = 0 := by exact_mod_cast balance
  have lim : (∑ i, (cost (z i) (z j) : ℝ)) ≤
      ∑ i, (credit (z i) (z j) : ℝ) := by exact_mod_cast budget
  refine le_trans ?_ (Finset.sum_le_sum fun i _ ↦ bound i)
  simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum, zero, zero_add]
  exact sub_nonneg.mpr (mul_le_mul_of_nonneg_left lim hd)

end UnivariateML.AsymmetricLogistic.Gap
