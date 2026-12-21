module

public import UnivariateML.Generic.Binary64Search
public import UnivariateML.Family.NormalRounding
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Integer comparisons for the joint normal fit

## Deviations
Finite words and the sample-size bound are hypotheses. The comparisons
use natural arithmetic. No claim is made here about storage or C++ execution.
-/

@[expose] public section

namespace UnivariateML.Normal.WordFit

open UnivariateML.Generic.Binary64 UnivariateML.Generic.ExactAccumulator

variable {n : ℕ}

private theorem scaled_cmp {v h : ℝ} {a d : ℕ} (hh : 0 < h) (hd : 0 < d)
    (eq : v * d = a * h) (k : ℕ) :
    (compare a (d * k) = .gt ↔ (k : ℝ) * h < v) ∧
    (compare a (d * k) = .eq ↔ (k : ℝ) * h = v) := by
  have hd' : (0 : ℝ) < d := by exact_mod_cast hd
  rw [Nat.compare_eq_gt, compare_eq_iff_eq, eq_comm (a := a),
    ← mul_lt_mul_iff_left₀ hd', ← mul_left_inj' hd'.ne', eq,
    mul_right_comm (k : ℝ) h, mul_lt_mul_iff_left₀ hh, mul_left_inj' hh.ne',
    mul_comm d k]
  exact_mod_cast And.intro Iff.rfl Iff.rfl

private theorem sd_zero (hn : 0 < n) (x : Fin n → ℝ) :
    sd x (mean x) = 0 ↔ ∀ i j, x i = x j := by
  have hp : (0 : ℝ) < n := by exact_mod_cast hn
  have hr : 0 ≤ residual x (mean x) := Finset.sum_nonneg fun i _ ↦ sq_nonneg _
  rw [sd, Real.sqrt_eq_zero (div_nonneg hr hp.le), div_eq_zero_iff, or_iff_left hp.ne',
    residual, Finset.sum_eq_zero_iff_of_nonneg (fun i _ ↦ sq_nonneg _)]
  simp only [Finset.mem_univ, forall_const, sq_eq_zero_iff, sub_eq_zero]
  constructor
  · exact fun h i j ↦ (h i).trans (h j).symm
  intro h i
  have eq : ∑ j, x j = (n : ℝ) * x i := by
    calc
      _ = ∑ _j : Fin n, x i := Finset.sum_congr rfl fun j _ ↦ h j i
      _ = _ := by simp
  rw [mean, eq, mul_div_cancel_left₀ _ hp.ne']

/-- The same exact sum determines the signed mean and the unrounded
variance. The spread numerator vanishes exactly on constant samples. -/
theorem signs (hn : 0 < n) (hn64 : n < 2 ^ 64) (d : Fin n → ℕ)
    (hf : ∀ i, finite (d i)) :
    let z := coord ∘ d
    let x := decode ∘ d
    let s := (signed z).natAbs
    let q := (squares z).toNat
    let D := n * q - s ^ 2
    Search.ExactCmp (fun k ↦ compare (2 * s) (n * k)) (mean x) ∧
    Search.ExactCmp (fun k ↦ compare (4 * D) (n ^ 2 * k ^ 2)) (sd x (mean x)) ∧
    (signed z < 0 ↔ mean x < 0) ∧ (D = 0 ↔ ∀ i j, x i = x j) := by
  intro z x s q D
  have hp : (0 : ℝ) < n := by exact_mod_cast hn
  have hu := unit_pos
  obtain ⟨hS, hQ⟩ := moments hn64 z fun i ↦ coord_bound (hf i)
  have hq : (q : ℤ) = squares z :=
    Int.toNat_of_nonneg (hQ.symm ▸ Finset.sum_nonneg fun i _ ↦ sq_nonneg _)
  have hs : (s : ℝ) = |(signed z : ℝ)| := by
    unfold s
    rw [Nat.cast_natAbs, Int.cast_abs]
  have sum : ∑ i, x i = (signed z : ℝ) * (2 * unit) := by
    rw [hS, Int.cast_sum, Finset.sum_mul]
    exact Finset.sum_congr rfl fun _ _ ↦ rfl
  have sqsum : ∑ i, x i ^ 2 = (q : ℝ) * (2 * unit) ^ 2 := by
    rw [← Int.cast_natCast, hq, hQ, Int.cast_sum, Finset.sum_mul]
    exact Finset.sum_congr rfl fun i _ ↦ by
      change ((z i : ℝ) * (2 * unit)) ^ 2 = _
      rw [mul_pow, Int.cast_pow]
  have m : mean x * n = (signed z : ℝ) * (2 * unit) := by
    rw [mean, div_mul_cancel₀ _ hp.ne', sum]
  have ss : sd x (mean x) ^ 2 * (n : ℝ) ^ 2 =
      (n * (q : ℝ) - (s : ℝ) ^ 2) * (2 * unit) ^ 2 := by
    rw [scaled_sd hn, sqsum, sum, hs, sq_abs]
    ring
  have le : s ^ 2 ≤ n * q := by
    have h : 0 ≤ (n : ℝ) * q - (s : ℝ) ^ 2 :=
      nonneg_of_mul_nonneg_left (ss ▸ show 0 ≤ sd x (mean x) ^ 2 * (n : ℝ) ^ 2 by positivity)
        (by positivity)
    exact_mod_cast sub_nonneg.mp h
  have eq : |sd x (mean x)| ^ 2 * ((n ^ 2 : ℕ) : ℝ) =
      ((4 * D : ℕ) : ℝ) * unit ^ 2 := by
    rw [sq_abs, Nat.cast_pow, ss]
    unfold D
    rw [Nat.cast_mul, Nat.cast_sub le, Nat.cast_pow, Nat.cast_mul]
    norm_num
    ring
  refine ⟨?_, ?_, ?_, ?_⟩
  · have me : |mean x| * n = ((2 * s : ℕ) : ℝ) * unit := by
      have e := congrArg abs m
      rw [abs_mul, abs_of_pos hp, abs_mul, abs_of_pos (by positivity : 0 < 2 * unit)] at e
      rw [e, Nat.cast_mul, hs, Nat.cast_ofNat]
      ring
    exact fun w _ ↦ scaled_cmp hu hn me (cut w)
  · intro w _
    have e := scaled_cmp (pow_pos hu 2) (pow_pos hn 2) eq (cut w ^ 2)
    have hc : 0 ≤ (cut w : ℝ) * unit := by positivity
    rw [Nat.cast_pow, ← mul_pow (cut w : ℝ) unit, sq_lt_sq₀ hc (abs_nonneg _),
      sq_eq_sq₀ hc (abs_nonneg _)] at e
    exact e
  · have h : (signed z : ℝ) < 0 ↔ mean x < 0 := by
      have h2 : 0 < 2 * unit := by positivity
      rw [mean, sum, div_neg_iff, mul_neg_iff]
      simp [hp, h2, not_lt_of_ge hp.le, not_lt_of_ge h2.le]
    exact_mod_cast h
  · rw [← sd_zero hn, ← Nat.cast_eq_zero (R := ℝ)]
    have e := eq
    rw [sq_abs] at e
    have hz := show sd x (mean x) ^ 2 * ((n ^ 2 : ℕ) : ℝ) = 0 ↔
        ((4 * D : ℕ) : ℝ) * unit ^ 2 = 0 by rw [e]
    simpa [mul_eq_zero, hn.ne', hu.ne', sq_eq_zero_iff] using hz.symm

end UnivariateML.Normal.WordFit
