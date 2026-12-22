module

public import UnivariateML.Family.AsymmetricPair
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Overflow of the power for tiny held shapes or narrow samples

Subtracting a multiple of the location score bounds the reciprocal power
by the log range times the smaller shape. Use a uniform bound on
the finite binary64 log excess range, the binade bound log 64 ≤ 6,
or log(x/y) ≤ (x-y)/y. For an interior pivot, bound each signed
log difference by a rational expression and sum with the appropriate shape.

## Deviations
This sufficient test requires nonconstant observations, positive excesses
in the stated range and a sufficiently small positive shape. The test gives
no scale word and makes no claim when it fails.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Pair

open Real Generic.Binary64 Public
open Weibull.Check (rational cast_rational)

variable {n : ℕ}

/-- Upper bound on a single shifted spread term, for pivot excess p. -/
def pivotCost (A B x p : ℚ) :=
  if p ≤ x then (x / p - p / x) / 2 * A else (p / x - x / p) / 2 * B

def Overflow (f : Model) (xs : Fin n → ℕ) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  (∀ i, rational (xs i) - f.threshold ∈ Set.Icc ((2 ^ 1074 : ℚ)⁻¹) (2 ^ 1025)) ∧
  0 < min f.upper f.lower ∧
  (4096 * min f.upper f.lower * 2 ^ 1024 ≤ 1 ∨
   (6 * min f.upper f.lower * 2 ^ 1024 ≤ 1 ∧
    ∀ i j, rational (xs i) - f.threshold ≤ 64 * (rational (xs j) - f.threshold)) ∨
   (∀ i j, (rational (xs i) - rational (xs j)) * min f.upper f.lower * 2 ^ 1024 ≤
      rational (xs j) - f.threshold) ∨
   ∃ j, (∑ i, pivotCost f.upper f.lower (rational (xs i) - f.threshold)
      (rational (xs j) - f.threshold)) * 2 ^ 1024 ≤ n)

instance (f : Model) (xs : Fin n → ℕ) : Decidable (Overflow f xs) := by
  unfold Overflow finite
  infer_instance

/-- The location score permits an arbitrary reference point in the spread score.
Use either the end corresponding to the smaller shape or a supplied pivot
and separate the contributions from observations on the two sides. -/
private theorem reciprocal_bound {A B c k w : ℝ} {y : Fin n → ℝ}
    (hn : Nonempty (Fin n)) (ha : 0 < A) (hb : 0 < B)
    (hy : (∀ i j, (y i - y j) * min A B ≤ w) ∨
      ∃ j, (∑ i, if y j ≤ y i then (y i - y j) * A else (y j - y i) * B) ≤ n * w)
    (hc : LocationScale.Score.loc (psi A B) y c k = 0)
    (hs : LocationScale.Score.spread (psi A B) y c k = 0) :
    k⁻¹ ≤ w := by
  let r (i : Fin n) := psi A B (k * (y i - c))
  have shift (d : ℝ) : ∑ i, ((y i - d) * r i - k⁻¹) = 0 := by
    calc
      _ = ∑ i, (((y i - c) * r i - k⁻¹) + (c - d) * r i) := by
        apply Finset.sum_congr rfl
        intro i _
        ring
      _ = 0 := by
        rw [Finset.sum_add_distrib, ← Finset.mul_sum]
        exact (show LocationScale.Score.spread (psi A B) y c k +
            (c - d) * LocationScale.Score.loc (psi A B) y c k = 0 by rw [hs, hc]; ring)
  have hr (i : Fin n) : -B < r i ∧ r i < A := by
    have h := psi_log_odds ha hb (show psi A B (k * (y i - c)) = r i from rfl)
    exact ⟨h.1, h.2.1⟩
  rcases hy with hy | ⟨j, sum⟩
  case inr =>
    have hsum : ∑ i, (y i - y j) * r i ≤ (n : ℝ) * w := by
      apply le_trans _ sum
      apply Finset.sum_le_sum
      intro i _
      split
      · rename_i le
        exact mul_le_mul_of_nonneg_left (hr i).2.le (sub_nonneg.mpr le)
      · rename_i lt
        rw [← neg_mul_neg, neg_sub]
        exact mul_le_mul_of_nonneg_left (neg_le.mp (hr i).1.le) (sub_nonneg.mpr (le_of_not_ge lt))
    have hv := shift (y j)
    rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
      sub_eq_zero] at hv
    rw [hv] at hsum
    have hn' : 0 < n := Fin.pos_iff_nonempty.mpr hn
    exact le_of_mul_le_mul_left hsum (by positivity)
  obtain ⟨d, bound⟩ : ∃ d : ℝ, ∀ i, (y i - d) * r i ≤ w := by
    rcases le_total A B with hab | hba
    · obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ y Finset.univ_nonempty
      refine ⟨y j, fun i ↦ ?_⟩
      simp only [min_eq_left hab] at hy
      exact (mul_le_mul_of_nonneg_left (hr i).2.le
        (sub_nonneg.mpr (hj i (Finset.mem_univ _)))).trans (hy i j)
    · obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ y Finset.univ_nonempty
      refine ⟨y j, fun i ↦ ?_⟩
      simp only [min_eq_right hba] at hy
      rw [← neg_mul_neg, neg_sub]
      exact (mul_le_mul_of_nonneg_left (neg_le.mp (hr i).1.le)
        (sub_nonneg.mpr (hj i (Finset.mem_univ _)))).trans
        (hy j i)
  by_contra! h
  have bad : ∑ i, ((y i - d) * r i - k⁻¹) < 0 :=
    Finset.sum_neg (fun i _ ↦ sub_neg.mpr ((bound i).trans_lt h)) Finset.univ_nonempty
  exact (shift d).not_lt bad

private theorem narrow {x y m : ℝ} (hx : 0 < x) (hy : 0 < y) (hm : 0 < m)
    (h : (x - y) * m * 2 ^ 1024 ≤ y) :
    (log x - log y) * m ≤ (2 ^ 1024 : ℝ)⁻¹ := by
  rw [← log_div hx.ne' hy.ne']
  apply (mul_le_mul_of_nonneg_right (log_le_sub_one_of_pos (div_pos hx hy)) hm.le).trans
  rw [div_sub_one hy.ne', div_mul_eq_mul_div, div_le_iff₀ hy, inv_mul_eq_div]
  exact (le_div_iff₀ (by positivity)).mpr h

private theorem log_six {x y : ℝ} (hx : 0 < x) (hy : 0 < y) (h : x ≤ 64 * y) :
    log x - log y ≤ 6 := by
  rw [← log_div hx.ne' hy.ne']
  apply (log_le_log (div_pos hx hy) ((div_le_iff₀ hy).mpr h)).trans
  rw [show (64 : ℝ) = 2 ^ 6 by norm_num, log_pow]
  norm_num
  linarith [log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 2)]

private theorem log_le_symmetric {x p : ℝ} (hp : 0 < p) (h : p ≤ x) :
    log x - log p ≤ (x / p - p / x) / 2 := by
  have hx := hp.trans_le h
  have ht : 1 ≤ x / p := (one_le_div hp).mpr h
  have bound := self_le_sinh_iff.mpr (log_nonneg ht)
  rw [sinh_eq, exp_neg, exp_log (div_pos hx hp), inv_div, log_div hx.ne' hp.ne'] at bound
  exact bound

private theorem cost_bound {A B x p : ℚ} (ha : 0 < A) (hb : 0 < B)
    (hx : 0 < x) (hp : 0 < p) :
    (if log p ≤ log x then (log x - log p) * A else (log p - log x) * B) ≤
      (pivotCost A B x p : ℝ) := by
  have hp' : (0 : ℝ) < p := Rat.cast_pos.mpr hp
  have hx' : (0 : ℝ) < x := Rat.cast_pos.mpr hx
  by_cases h : p ≤ x <;> simp only [log_le_log_iff hp' hx', Rat.cast_le,
    pivotCost, h, ite_false, ite_true] <;> push_cast
  · exact mul_le_mul_of_nonneg_right (log_le_symmetric hp' (Rat.cast_le.mpr h))
      (Rat.cast_pos.mpr ha).le
  · exact mul_le_mul_of_nonneg_right (log_le_symmetric hx' (Rat.cast_le.mpr (le_of_not_ge h)))
      (Rat.cast_pos.mpr hb).le

set_option exponentiation.threshold 5000 in
private theorem cut_small :
    (cut (stop - 1) : ℝ) * unit * (2 ^ 1024 : ℝ)⁻¹ < 1 := by
  norm_num [cut, stop, mantissa, shift, exponent, unit]

set_option exponentiation.threshold 5000 in
/-- The real maximum exists uniquely, but its first public coordinate is
strictly above the last finite binary64 rounding cut. -/
theorem overflow {f : Model} {xs : Fin n → ℕ} (h : Overflow f xs) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      (cut (stop - 1) : ℝ) * unit < p.1 := by
  obtain ⟨fin, ⟨i, j, hij⟩, ranges, hm, shape⟩ := h
  obtain ⟨ha, hb⟩ := lt_min_iff.mp hm
  have bounds (l : Fin n) : (decode ∘ xs) l - (f.threshold : ℝ) ∈
      Set.Icc ((2 ^ 1074 : ℝ)⁻¹) (2 ^ 1025) := by
    have hl := (ranges l).1
    have hu := (ranges l).2
    rw [Function.comp_apply, ← cast_rational]
    constructor
    · simpa only [Rat.cast_inv, Rat.cast_pow, Rat.cast_ofNat, Rat.cast_sub] using
        (Rat.cast_le (K := ℝ)).mpr hl
    · exact_mod_cast hu
  have hx (l : Fin n) : (f.threshold : ℝ) < (decode ∘ xs) l :=
    sub_pos.mp (lt_of_lt_of_le (by positivity) (bounds l).1)
  have hne : LocationScale.Nonconstant (decode ∘ xs) := by
    refine ⟨i, j, ?_⟩
    rw [Function.comp_apply, Function.comp_apply, ← cast_rational, ← cast_rational]
    exact_mod_cast hij
  have hy (l : Fin n) : logs f (decode ∘ xs) l ∈ Set.Icc (-2048 : ℝ) 2048 := by
    have ht : log 2 ≤ 1 := by linarith [log_le_sub_one_of_pos (by norm_num : (0 : ℝ) < 2)]
    constructor
    · apply le_trans _ (log_le_log (by positivity) (bounds l).1)
      rw [log_inv, log_pow]
      norm_num
      linarith
    · apply le_trans (log_le_log (sub_pos.mpr (hx l)) (bounds l).2)
      rw [log_pow]
      norm_num
      linarith
  obtain ⟨p, hp, win, hu, ht⟩ := maximum hx hne ha hb
  refine ⟨fin, p, hp, win, hu, ?_⟩
  unfold objective at ht
  obtain ⟨hc, hs⟩ := LocationScale.Score.scores (loss_deriv _ _) ht
  simp only [transform, inv_inv] at hc hs
  let y := logs f (decode ∘ xs)
  have range : (∀ a b, (y a - y b) * min (f.upper : ℝ) (f.lower : ℝ) ≤ (2 ^ 1024 : ℝ)⁻¹) ∨
      ∃ j, (∑ i, if y j ≤ y i then (y i - y j) * f.upper else (y j - y i) * f.lower) ≤
        (n : ℝ) * (2 ^ 1024 : ℝ)⁻¹ := by
    rcases shape with tiny | ⟨small, ratio⟩ | close | ⟨m, avg⟩
    · left
      intro a b
      rw [← Rat.cast_min]
      apply (mul_le_mul_of_nonneg_right (show y a - y b ≤ 4096 by
        unfold y
        linarith [(hy a).2, (hy b).1]) (Rat.cast_pos.mpr hm).le).trans
      rw [← one_div, le_div_iff₀ (by positivity)]
      exact_mod_cast tiny
    · left
      intro a b
      rw [← Rat.cast_min]
      have rel := (Rat.cast_le (K := ℝ)).mpr (ratio a b)
      push_cast [cast_rational] at rel
      apply (mul_le_mul_of_nonneg_right (log_six (sub_pos.mpr (hx a))
        (sub_pos.mpr (hx b)) rel) (Rat.cast_pos.mpr hm).le).trans
      rw [← one_div, le_div_iff₀ (by positivity)]
      exact_mod_cast small
    · left
      intro a b
      rw [← Rat.cast_min]
      apply narrow (sub_pos.mpr (hx a)) (sub_pos.mpr (hx b)) (Rat.cast_pos.mpr hm)
      rw [sub_sub_sub_cancel_right, Function.comp_apply, Function.comp_apply,
        ← cast_rational, ← cast_rational]
      exact_mod_cast close a b
    · refine .inr ⟨m, ?_⟩
      have positive (l : Fin n) : 0 < rational (xs l) - f.threshold :=
        lt_of_lt_of_le (by positivity) (ranges l).1
      have costs := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦
        cost_bound ha hb (positive i) (positive m)
      simp only [Rat.cast_sub, cast_rational] at costs
      apply costs.trans
      rw [← div_eq_mul_inv, le_div_iff₀ (by positivity)]
      have h := (Rat.cast_le (K := ℝ)).mpr avg
      push_cast [cast_rational] at h
      exact h
  have bound := reciprocal_bound ⟨i⟩ (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb) range hc hs
  have hcut : 0 ≤ (cut (stop - 1) : ℝ) * unit := mul_nonneg (Nat.cast_nonneg _) unit_pos.le
  apply (div_lt_one (show 0 < p.1 from hp.1)).mp
  rw [div_eq_mul_inv]
  exact (mul_le_mul_of_nonneg_left bound hcut).trans_lt cut_small

end UnivariateML.AsymmetricLogistic.Pair
