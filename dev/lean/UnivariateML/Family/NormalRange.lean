module

public import UnivariateML.Generic.Binary64
public import UnivariateML.Family.ClosedForm
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Range of the joint normal coefficients

## Deviations
These bounds concern decoded finite words and real sample moments. They
also apply to constant data, where those moments do not give a joint MLE.
The domain flag theorem assumes successful rounding of a nonnegative target.
-/

@[expose] public section

namespace UnivariateML.Normal.WordFit

open UnivariateML.Generic.Binary64

private theorem below_cut {w m : ℕ} (h : mag w ≤ m) :
    |decode w| < (cut m : ℝ) * unit := by
  have hp := unit_pos
  have hpoint : |decode w| = point unit (mag w) := by
    rw [decode, abs_mul, abs_of_pos (by positivity : 0 < 2 * unit)]
    unfold coord point
    split <;> simp
  rw [hpoint, cut_value]
  have le := (point_strict hp).monotone h
  have lt := point_strict hp (Nat.lt_succ_self m)
  linarith

private theorem moments_lt {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {b : ℝ} (hb : ∀ i, |x i| < b) :
    |mean x| < b ∧ |sd x (mean x)| < b := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have pos : 0 < b := (abs_nonneg _).trans_lt (hb ⟨0, hn⟩)
  have hr : 0 ≤ residual x (mean x) := Finset.sum_nonneg fun i _ ↦ sq_nonneg _
  have he : residual x (mean x) + n * (mean x) ^ 2 = ∑ i, x i ^ 2 := by
    simp only [residual, sub_sq, Finset.sum_add_distrib, Finset.sum_sub_distrib,
      ← Finset.sum_mul, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul]
    unfold mean
    field_simp
    ring
  have hsum : (∑ i, x i ^ 2) < n * b ^ 2 := by
    have : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
    calc
      _ < ∑ _i : Fin n, b ^ 2 := by
        apply Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
        intro i _
        simpa only [sq_abs] using (sq_lt_sq₀ (abs_nonneg _) pos.le).mpr (hb i)
      _ = _ := by simp
  rw [← he] at hsum
  rw [← sq_lt_sq₀ (abs_nonneg _) pos.le, ← sq_lt_sq₀ (abs_nonneg (sd x (mean x))) pos.le,
    sq_abs, sq_abs, sd, Real.sq_sqrt (div_nonneg hr hn'.le), div_lt_iff₀ hn']
  exact ⟨(mul_lt_mul_iff_right₀ hn').mp (lt_of_le_of_lt (le_add_of_nonneg_left hr) hsum),
    by rw [mul_comm]; exact lt_of_le_of_lt (le_add_of_nonneg_right (by positivity)) hsum⟩

/-- Both real coefficients lie strictly below the overflow threshold in magnitude. -/
theorem range_bounds {n : ℕ} (hn : 0 < n) (d : Fin n → ℕ) (hf : ∀ i, finite (d i)) :
    let x := decode ∘ d
    |mean x| < (cut (stop - 1) : ℝ) * unit ∧ |sd x (mean x)| < (cut (stop - 1) : ℝ) * unit :=
  moments_lt hn (decode ∘ d) (fun i ↦ below_cut (Nat.le_sub_one_of_lt (hf i).2))

/-- A nonnegative target rounds to a positive decoded value exactly when
the returned word is nonzero. This includes positive targets rounding to +0. -/
theorem positive_iff {v : ℝ} {w : ℕ} (hv : 0 ≤ v) (hr : rounds v w) :
    w ≠ 0 ↔ 0 < decode w := by
  have hs := hr.2.1.mpr hv
  have hp := unit_pos
  rw [decode, coord, ite_eq_left hs, mag, Nat.mod_eq_of_lt hs, Int.cast_natCast]
  constructor
  · intro hz
    have hgrid : 0 < grid w := (Nat.zero_le _).trans_lt (grid_strict (Nat.pos_of_ne_zero hz))
    positivity
  · intro h hz
    subst w
    rw [show grid 0 = 0 by decide, Nat.cast_zero, zero_mul] at h
    exact lt_irrefl _ h

end UnivariateML.Normal.WordFit
