module

public import UnivariateML.Family.Lomax
public import UnivariateML.Generic.Binary64
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Midpoints for the Lomax rate with held shape

After clearing denominators in the log-rate score, the odd factor of
a binary64 midpoint divides the sample size. For a cut above a normal
word this factor exceeds 2^53.

## Deviations

This obstruction applies to positive observations and held shape.
It allows ties in the subnormal range, including at the zero boundary.
-/

@[expose] public section
namespace UnivariateML.Lomax.Midpoint
open Set Real Generic.Binary64

variable {n D B C : ℕ}

private def Multiple (D : ℕ) (a : ℝ) : Prop :=
  ∃ u v : ℕ, Nat.Coprime D v ∧ a * v = (D : ℝ) * u

private theorem add (a b : ℝ) (ha : Multiple D a) (hb : Multiple D b) :
    Multiple D (a + b) := by
  obtain ⟨u, v, hv, hu⟩ := ha
  obtain ⟨w, z, hz, hw⟩ := hb
  refine ⟨u*z+w*v, v*z, hv.mul_right hz, ?_⟩
  push_cast
  linear_combination (z : ℝ) * hu + (v : ℝ) * hw

private theorem term (K R X : ℕ) (hb : 0 < B) (hc : 0 < C)
    (db : Nat.Coprime D B) (dc : Nat.Coprime D C) :
    Multiple D (((K : ℝ) / C + 1) * (1 - (1 + (D : ℝ) * R / B * (X / (C : ℝ)))⁻¹)) := by
  refine ⟨(K+C)*R*X, C*(B*C+D*(R*X)), dc.mul_right
    ((Nat.coprime_add_mul_left_right _ _ _).mpr (db.mul_right dc)), ?_⟩
  push_cast
  have h : 0 < 1 + (D : ℝ) * R / B * (X / (C : ℝ)) := by positivity
  field_simp
  ring

/-- Coprime denominators suffice for the divisibility obstruction. -/
theorem score_dvd (X : Fin n → ℕ) (K R : ℕ) {t : ℝ} (hb : 0 < B) (hc : 0 < C)
    (db : Nat.Coprime D B) (dc : Nat.Coprime D C)
    (ht : exp t = (D : ℝ) * R / B)
    (zero : logRateScore (fun i ↦ X i / (C : ℝ)) (K / (C : ℝ)) t = 0) :
    D ∣ n := by
  unfold logRateScore at zero
  rw [ht, Finset.mul_sum, sub_eq_zero] at zero
  have H : Multiple D n := by
    rw [zero]
    exact Finset.sum_induction _ (Multiple D) add ⟨0, 1, by simp, by simp⟩
      (fun i _ ↦ term K R (X i) hb hc db dc)
  obtain ⟨u, v, hv, h⟩ := H
  exact hv.dvd_of_dvd_mul_right ⟨u, by exact_mod_cast h⟩

private theorem decode_fraction {w : ℕ} (hw : 0 < decode w) :
    decode w = ((grid (mag w) * 2 : ℕ) : ℝ) / ((2 ^ 1075 : ℕ) : ℝ) := by
  have hp := unit_pos
  unfold decode coord at hw ⊢
  split
  · simp only [Nat.cast_mul, Nat.cast_pow, Nat.cast_ofNat, Int.cast_natCast]
    rw [unit, div_eq_mul_inv, mul_assoc]
  · rename_i h
    rw [ite_eq_right h, Int.cast_neg, Int.cast_natCast, neg_mul] at hw
    exact False.elim (hw.not_ge (neg_nonpos.mpr (by positivity)))

set_option exponentiation.threshold 1075 in
/-- At any positive cut, the odd part of its numerator divides the sample size. -/
theorem cut_dvd {xs : Fin n → ℕ} {κ w : ℕ} {t : ℝ}
    (hx : ∀ i, 0 < (decode ∘ xs) i) (hk : 0 < decode κ)
    (ht : exp t = (cut w : ℝ) * unit)
    (zero : logRateScore (decode ∘ xs) (decode κ) t = 0) :
    2 * mantissa w + 1 ∣ n := by
  have co : Nat.Coprime (2 * mantissa w + 1) (2 ^ 1075) :=
    (Nat.coprime_two_right.mpr ⟨mantissa w, rfl⟩).pow_right _
  apply score_dvd (fun i ↦ grid (mag (xs i)) * 2) (grid (mag κ) * 2)
    (2 ^ shift w) (t := t) (by positivity) (by positivity) co co
  · rw [ht, cut, unit, div_eq_mul_inv]
    simp only [Nat.cast_mul, Nat.cast_pow, Nat.cast_add, Nat.cast_one, Nat.cast_ofNat]
  · rw [show decode ∘ xs = fun i ↦ ((grid (mag (xs i)) * 2 : ℕ) : ℝ) /
        ((2 ^ 1075 : ℕ) : ℝ) from funext fun i ↦ decode_fraction (hx i),
        decode_fraction hk] at zero
    exact zero

/-- Necessary divisibility for a held-shape rate tie, including subnormal cuts. -/
theorem tie_dvd {xs : Fin n → ℕ} {κ w : ℕ} {r : ℝ}
    (hn : 0 < n) (hx : ∀ i, 0 < (decode ∘ xs) i)
    (hk : 0 < decode κ) (hr : 0 < r)
    (best : IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) r)
    (eq : r = (cut w : ℝ) * unit) : 2 * mantissa w + 1 ∣ n := by
  have mx : IsMaxOn (fun s ↦ logLik (decode ∘ xs) (decode κ) (exp s)) univ (log r) := by
    intro t _
    change logLik _ _ (exp t) ≤ logLik _ _ (exp (log r))
    rw [exp_log hr]
    exact best (exp_pos t)
  have zero := (mx.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero
    ((heldShape_score_strictAnti hn hx hk).1 (log r))
  exact cut_dvd hx hk ((exp_log hr).trans eq) zero

/-- The positive rate MLE cannot be a cut whose lower word is normal. -/
theorem no_normal_tie {xs : Fin n → ℕ} {κ w : ℕ} {r : ℝ}
    (hn : 0 < n) (small : n ≤ 2 ^ 53) (hx : ∀ i, 0 < (decode ∘ xs) i)
    (hk : 0 < decode κ) (hr : 0 < r)
    (best : IsMaxOn (logLik (decode ∘ xs) (decode κ)) (Ioi 0) r)
    (normal : exponent w ≠ 0) : r ≠ (cut w : ℝ) * unit := by
  intro eq
  have bound := Nat.le_of_dvd hn (tie_dvd hn hx hk hr best eq)
  rw [mantissa, ite_eq_right normal] at bound
  omega

end UnivariateML.Lomax.Midpoint
