module

public import UnivariateML.Generic.Binary64Search
public import UnivariateML.Family.Huber
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Huber certificates at fixed cutoff

An interval candidate uses the mean absolute deviation at a median.
A core candidate uses the centered sum of squares and a quadratic root.
A signed binary64 search rounds any rational affine function of that root.

## Deviations

The split checks use real witnesses. The word theorem assumes rational
quadratic and affine coefficients and a positive root. Sorting, finding a
split, constructing coefficients from input words and matching an external
implementation remain separate.
-/

@[expose] public section

open Set

namespace UnivariateML.Huber

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {ε s μ : ℝ}

private theorem outside (hn : 0 < n) (i : Fin n) :
    x i ≤ Laplace.lowerMedian x hn ∨ Laplace.upperMedian x hn ≤ x i := by
  obtain ⟨j, rfl⟩ := (Tuple.sort x).surjective i
  by_cases h : j.val ≤ (n - 1) / 2
  · exact Or.inl (Tuple.monotone_sort x
      (show j ≤ (⟨(n - 1) / 2, by omega⟩ : Fin n) from h))
  · exact Or.inr (Tuple.monotone_sort x
      (show (⟨n / 2, by omega⟩ : Fin n) ≤ j from show n / 2 ≤ j.val by omega))

private theorem tail_product (hn : 0 < n) (he : 0 < ε) (hs : 0 < s)
    (hm : μ ∈ erodedMedian ε x hn s) (i : Fin n) :
    clip ε ((x i - μ) / s) * ((x i - μ) / s) = ε * |x i - μ| / s := by
  obtain ⟨hl, hu⟩ := hm
  rcases outside (x := x) hn i with hi | hi
  · have h : (x i - μ) / s ≤ -ε := (div_le_iff₀ hs).mpr (by linarith)
    rw [clip, min_eq_right (h.trans (by linarith)), max_eq_left h,
      abs_of_nonpos (show x i - μ ≤ 0 by linarith [mul_pos he hs])]
    ring
  · have h : ε ≤ (x i - μ) / s := (le_div_iff₀ hs).mpr (by linarith)
    rw [clip, min_eq_left h, max_eq_right (by linarith : -ε ≤ ε),
      abs_of_nonneg (show 0 ≤ x i - μ by linarith [mul_pos he hs]), mul_div_assoc]

/-- The all-tail candidate scale is ε times the mean absolute deviation.
When the eroded gap is nonempty it gives the entire joint maximizing set,
including the equality case where the two endpoints coincide. -/
theorem joint_all_tail (hn : 0 < n) (he : 0 < ε) (hs : 0 < s)
    (heq : s = ε * Laplace.meanAbsDev x (Laplace.lowerMedian x hn))
    (hgap : Laplace.lowerMedian x hn + ε * s ≤ Laplace.upperMedian x hn - ε * s) :
    jointMaximizers ε x =
      Icc (Laplace.lowerMedian x hn + ε * s) (Laplace.upperMedian x hn - ε * s) ×ˢ {s} := by
  let a := Laplace.lowerMedian x hn
  let m := a + ε * s
  have hm : m ∈ erodedMedian ε x hn s := ⟨le_rfl, hgap⟩
  have hloc : m ∈ locationMaximizers ε x s := by
    rw [heldScale_interval hn he hs ⟨m, hm⟩]
    exact hm
  have hmed : m ∈ Laplace.medianSet x hn := by
    change a ≤ m ∧ m ≤ Laplace.upperMedian x hn
    change a + ε * s ≤ Laplace.upperMedian x hn - ε * s at hgap
    dsimp [m]
    constructor <;> linarith [mul_pos he hs]
  have ha : a ∈ Laplace.medianSet x hn := ⟨le_rfl, hmed.1.trans hmed.2⟩
  rw [Laplace.meanAbsDev_eq_of_mem_medianSet hn ha hmed] at heq
  have hscale : ∑ i, clip ε ((x i - m) / s) * ((x i - m) / s) = (n : ℝ) := by
    simp_rw [tail_product hn he hs hm]
    rw [← Finset.sum_div, ← Finset.mul_sum, div_eq_iff hs.ne']
    unfold Laplace.meanAbsDev at heq
    rw [← mul_div_assoc, eq_div_iff (by positivity : (n : ℝ) ≠ 0)] at heq
    exact heq.symm.trans (mul_comm _ _)
  exact joint_interval hn he
    (joint_of_scores he hs x ((mem_locationMaximizers_iff he hs x m).mp hloc) hscale) ⟨m, hm⟩

/-- For a split, w is the core indicator and d the signed tail indicator.
At a knot either adjacent piece is valid. -/
def piece (ε s μ y w d : ℝ) : Prop :=
  (w = 1 ∧ d = 0 ∧ μ - ε * s ≤ y ∧ y ≤ μ + ε * s) ∨
  (w = 0 ∧ d = -1 ∧ y ≤ μ - ε * s) ∨
  (w = 0 ∧ d = 1 ∧ μ + ε * s ≤ y)

private theorem clip_piece (he : 0 < ε) (hs : 0 < s) {y w d : ℝ}
    (h : piece ε s μ y w d) :
    s * clip ε ((y - μ) / s) = w * (y - μ) + ε * s * d := by
  rcases h with ⟨rfl, rfl, hl, hu⟩ | ⟨rfl, rfl, hl⟩ | ⟨rfl, rfl, hu⟩
  · have h₁ : -ε ≤ (y - μ) / s := (le_div_iff₀ hs).mpr (by linarith)
    have h₂ : (y - μ) / s ≤ ε := (div_le_iff₀ hs).mpr (by linarith)
    rw [clip, min_eq_right h₂, max_eq_right h₁, mul_div_cancel₀ _ hs.ne']
    ring
  · have h₁ : (y - μ) / s ≤ -ε := (div_le_iff₀ hs).mpr (by linarith)
    rw [clip, min_eq_right (h₁.trans (by linarith)), max_eq_left h₁]
    ring
  · have h₁ : ε ≤ (y - μ) / s := (le_div_iff₀ hs).mpr (by linarith)
    rw [clip, min_eq_left h₁, max_eq_right (by linarith : -ε ≤ ε)]
    ring

/-- A signed tail count fixes the displacement from the core mean.
Multiplying the clipped score by the residual centered at this mean
eliminates the displacement term from the scale quadratic. -/
theorem joint_active (he : 0 < ε) (hs : 0 < s) {a b : ℝ} (w d : Fin n → ℝ)
    (hp : ∀ i, piece ε s (a + b * s) (x i) (w i) (d i))
    (hm : ∑ i, w i * (x i - a) = 0)
    (hb : b * ∑ i, w i = ε * ∑ i, d i)
    (hq : (n : ℝ) * s ^ 2 = (∑ i, w i * (x i - a) ^ 2) +
      ε * s * ∑ i, d i * (x i - a)) :
    (a + b * s, s) ∈ jointMaximizers ε x := by
  let c (i : Fin n) := clip ε ((x i - (a + b * s)) / s)
  have hc (i : Fin n) : s * c i =
      w i * (x i - a) - b * s * w i + ε * s * d i := by
    dsimp [c]
    rw [clip_piece he hs (hp i)]
    ring
  have hloc : ∑ i, c i = 0 := by
    apply mul_left_cancel₀ hs.ne'
    rw [Finset.mul_sum, mul_zero]
    simp_rw [hc]
    rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, hm, ← Finset.mul_sum,
      ← Finset.mul_sum]
    linear_combination -s * hb
  apply joint_of_scores he hs x hloc
  have hi (i : Fin n) :
      s ^ 2 * (c i * ((x i - (a + b * s)) / s)) =
      w i * (x i - a) ^ 2 - b * s * (w i * (x i - a)) +
        ε * s * (d i * (x i - a)) - b * s ^ 2 * c i := by
    field_simp
    linear_combination (x i - a) * hc i
  apply mul_left_cancel₀ (pow_ne_zero 2 hs.ne')
  change s ^ 2 * (∑ i, c i * ((x i - (a + b * s)) / s)) = s ^ 2 * n
  rw [Finset.mul_sum]
  simp_rw [hi]
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    ← Finset.mul_sum, ← Finset.mul_sum, ← Finset.mul_sum, hloc, hm]
  linarith

/-- The gap test eliminates the remaining possibility of nonunique location. -/
theorem joint_active_singleton (hn : 0 < n) (he : 0 < ε) (hs : 0 < s)
    {a b : ℝ} (w d : Fin n → ℝ)
    (hp : ∀ i, piece ε s (a + b * s) (x i) (w i) (d i))
    (hm : ∑ i, w i * (x i - a) = 0)
    (hb : b * ∑ i, w i = ε * ∑ i, d i)
    (hq : (n : ℝ) * s ^ 2 = (∑ i, w i * (x i - a) ^ 2) +
      ε * s * ∑ i, d i * (x i - a))
    (hgap : Laplace.upperMedian x hn - Laplace.lowerMedian x hn ≤ 2 * (ε * s)) :
    jointMaximizers ε x = {(a + b * s, s)} := by
  have h := joint_active he hs w d hp hm hb hq
  obtain ⟨y, _, hu⟩ := (joint_unique_iff hn he h).mpr hgap
  exact Set.eq_singleton_iff_unique_mem.mpr ⟨h, fun z hz ↦ (hu z hz).trans (hu _ h).symm⟩

/-- The sign of a positive scale minus a positive cut follows by evaluating
the quadratic at the cut. This includes exact midpoint equality. -/
theorem quadratic_cut {L C t : ℝ} (hs : 0 < s) (ht : 0 < t) (hc : 0 ≤ C)
    (hq : s ^ 2 = L * s + C) :
    ∃ k > (0 : ℝ), C + L * t - t ^ 2 = k * (s - t) := by
  have h : L ≤ s := le_of_mul_le_mul_right (by linarith : L * s ≤ s * s) hs
  refine ⟨s - L + t, by linarith, ?_⟩
  linear_combination -hq

end

namespace Active

open Generic.Binary64 Generic.Binary64.Search

/-- Rational proxy for the sign of p + q s. -/
def test (L C p q : ℚ) : ℚ :=
  let t := -p / q
  if q = 0 then p else if t ≤ 0 then q else q * (C + L * t - t ^ 2)

variable {L C : ℚ} {s : ℝ}

/-- Exact sign including equality, without constructing the irrational root. -/
theorem test_correct (hs : 0 < s) (hc : 0 ≤ C) (hq : s ^ 2 = L * s + C)
    (p q : ℚ) :
    ∃ k > (0 : ℝ), (test L C p q : ℝ) = k * (p + q * s) := by
  by_cases h : q = 0
  · exact ⟨1, one_pos, by simp [test, h]⟩
  let t := -p / q
  have eq : (p : ℝ) + q * s = q * (s - t) := by
    have h' : (q : ℝ) ≠ 0 := by exact_mod_cast h
    dsimp [t]
    push_cast
    field_simp
    ring
  rw [eq]
  change ∃ k > (0 : ℝ), ((if q = 0 then p else if t ≤ 0 then q else
    q * (C + L * t - t ^ 2) : ℚ) : ℝ) = _
  rw [ite_eq_right h]
  split
  · rename_i ht
    have hp : 0 < s - t := sub_pos.mpr (lt_of_le_of_lt (by exact_mod_cast ht) hs)
    refine ⟨_, inv_pos.mpr hp, ?_⟩
    rw [mul_left_comm, inv_mul_cancel₀ hp.ne', mul_one]
  · rename_i ht
    obtain ⟨k, hk, he⟩ := quadratic_cut hs
      (by exact_mod_cast lt_of_not_ge ht : (0 : ℝ) < t)
      (by exact_mod_cast hc : (0 : ℝ) ≤ C) hq
    refine ⟨k, hk, ?_⟩
    push_cast
    rw [he, mul_left_comm]

def magnitude (L C p q u : ℚ) : ℚ :=
  if test L C p q < 0 then test L C (-p - u) (-q) else test L C (p - u) q

private theorem magnitude_correct (hs : 0 < s) (hc : 0 ≤ C)
    (hq : s ^ 2 = L * s + C) (p q u : ℚ) :
    ∃ k > (0 : ℝ), (magnitude L C p q u : ℝ) = k * (|p + q * s| - u) := by
  obtain ⟨a, ha, he⟩ := test_correct hs hc hq p q
  have hn : test L C p q < 0 ↔ (p : ℝ) + q * s < 0 := by
    rw [← Rat.cast_lt_zero (K := ℝ), he]
    simp [mul_neg_iff, ha, ha.not_gt]
  unfold magnitude
  split
  · rename_i h
    rw [abs_of_neg (hn.mp h)]
    obtain ⟨k, hk, eq⟩ := test_correct hs hc hq (-p - u) (-q)
    refine ⟨k, hk, ?_⟩
    rw [eq]
    push_cast
    ring
  · rename_i h
    rw [abs_of_nonneg (le_of_not_gt (mt hn.mpr h))]
    obtain ⟨k, hk, eq⟩ := test_correct hs hc hq (p - u) q
    refine ⟨k, hk, ?_⟩
    rw [eq]
    push_cast
    ring

def cmp (L C p q : ℚ) (j : ℕ) : Ordering :=
  let y := magnitude L C p q (j * (2 ^ 1075 : ℚ)⁻¹)
  if 0 < y then .gt else if y = 0 then .eq else .lt

def word (L C p q : ℚ) : Option ℕ :=
  result (cmp L C p q) (decide (test L C p q < 0))

private theorem signs (y : ℚ) :
    ((if 0 < y then Ordering.gt else if y = 0 then .eq else .lt) = .gt ↔ 0 < y) ∧
    ((if 0 < y then Ordering.gt else if y = 0 then .eq else .lt) = .eq ↔ y = 0) := by
  split_ifs <;> grind

/-- Signed nearest-even binary64 search for any affine function of the scale. -/
theorem word_correct (hs : 0 < s) (hc : 0 ≤ C) (hq : s ^ 2 = L * s + C) (p q : ℚ) :
    (∀ w, word L C p q = some w → rounds (p + q * s) w) ∧
    (word L C p q = none ↔ (cut (stop - 1) : ℝ) * unit ≤ |p + q * s|) := by
  have hv : ExactCmp (cmp L C p q) (p + q * s) := by
    intro w _
    let t := (cut w : ℚ) * (2 ^ 1075 : ℚ)⁻¹
    have ht : (t : ℝ) = (cut w : ℝ) * unit := by simp [t, unit]
    obtain ⟨k, hk, eq⟩ := magnitude_correct hs hc hq p q t
    have h₁ : 0 < magnitude L C p q t ↔ (t : ℝ) < |p + q * s| := by
      rw [← Rat.cast_pos (K := ℝ), eq, mul_pos_iff_of_pos_left hk, sub_pos]
    have h₂ : magnitude L C p q t = 0 ↔ (t : ℝ) = |p + q * s| := by
      rw [← Rat.cast_eq_zero (α := ℝ), eq, mul_eq_zero, or_iff_right hk.ne',
        sub_eq_zero, eq_comm]
    rw [← ht, ← h₁, ← h₂]
    exact signs (magnitude L C p q t)
  have hn : decide (test L C p q < 0) = true ↔ (p : ℝ) + q * s < 0 := by
    obtain ⟨k, hk, he⟩ := test_correct hs hc hq p q
    rw [decide_eq_true_eq, ← Rat.cast_lt_zero (K := ℝ), he]
    simp [mul_neg_iff, hk, hk.not_gt]
  exact ⟨fun _ r ↦ result_rounds hv hn r, overflow_iff hv _⟩

end Active

end UnivariateML.Huber
