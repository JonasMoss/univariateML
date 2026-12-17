module

public import Mathlib.Analysis.Convex.Function
public import Mathlib.Algebra.Order.Archimedean.Real.Basic
import Mathlib.Algebra.BigOperators.Intervals
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
# Finite confinement for convex smoothing penalties

Suppose ordered marks, indexed from zero, lie below an affine envelope
`A + B * i`. Pair the first `m` marks in reverse order. If the midpoint of
each pair is at most the displacement, convexity forces an average loss of
at least `ψ 0`, independently of width. Taking the ceiling of twice the
excess displacement divided by the spacing bound gives a finite upper
bound for displacement. A fixed number of marks then bounds width.

## Deviations

This is a sufficient criterion for a single edge. The application must
bound all partial losses by the unpenalized gain, verify availability of
the needed ranks and prove `b * B < 2 * ψ 0`. For Gaussian smoothing
`ψ 0 = log 2`, leaving room for slopes and spacings slightly above one.
-/

public section

open Finset

namespace Asymptotics.SmoothingGap

variable {ψ : ℝ → ℝ} {A B b : ℝ}

/-- Pairing from the ends avoids an integral estimate for the penalty. -/
theorem prefix_lower (hm : Antitone ψ) (hc : ConvexOn ℝ Set.univ ψ)
    {m : ℕ} {y : ℕ → ℝ} {x t : ℝ} (ht : 0 < t)
    (henv : ∀ i < m, y i ≤ A + B * i) (hx : 2 * A + B * (m - 1 : ℝ) ≤ 2 * x) :
    (m : ℝ) * ψ 0 ≤ ∑ i ∈ range m, ψ ((y i - x) / t) := by
  let f := fun i ↦ ψ ((y i - x) / t)
  have hpair (i : ℕ) (hi : i ∈ range m) : ψ 0 + ψ 0 ≤ f i + f (m - 1 - i) := by
    have him := mem_range.mp hi
    have hj := henv (m - 1 - i) (by omega)
    rw [Nat.cast_sub (by omega : i ≤ m - 1), Nat.cast_sub (by omega : 1 ≤ m), Nat.cast_one] at hj
    have hsum : (y i - x) / t + (y (m - 1 - i) - x) / t ≤ 0 := by
      rw [← add_div]
      exact div_nonpos_of_nonpos_of_nonneg (by linarith only [hx, hj, henv i him]) ht.le
    have hmid := hc.2 (Set.mem_univ ((y i - x) / t)) (Set.mem_univ ((y (m - 1 - i) - x) / t))
      (by norm_num : (0 : ℝ) ≤ 1 / 2) (by norm_num : (0 : ℝ) ≤ 1 / 2) (by norm_num)
    simp only [smul_eq_mul] at hmid
    have h := (hm (by linarith only [hsum] : 1 / 2 * ((y i - x) / t) +
      1 / 2 * ((y (m - 1 - i) - x) / t) ≤ 0)).trans hmid
    dsimp [f]
    linarith only [h]
  have h := sum_le_sum hpair
  rw [sum_const, card_range, nsmul_eq_mul, sum_add_distrib, sum_range_reflect f m] at h
  change (m : ℝ) * ψ 0 ≤ ∑ i ∈ range m, f i
  linarith only [h]

/-- All competitive positive widths and displacements fit in a single upper
window, independently of the sample size and of the particular marks. -/
theorem convex_window (hp : ∀ z, 0 < ψ z) (hm : Antitone ψ) (hc : ConvexOn ℝ Set.univ ψ)
    (hA : 0 ≤ A) (hB : 0 < B) (hb : 0 < b) (hcut : b * B < 2 * ψ 0) :
    ∃ J : ℕ, ∃ M : ℝ, 0 < M ∧ ∀ {N : ℕ} {y : ℕ → ℝ} {x t : ℝ},
      J ≤ N → 0 < t → 2 * x ≤ B * N → (∀ i < N, y i ≤ A + B * i) →
      (∀ m ≤ N, (∑ i ∈ range m, ψ ((y i - x) / t)) ≤ b * x) →
      0 ≤ x ∧ x ≤ M ∧ t ≤ M := by
  let D := 2 * ψ 0 * A / (2 * ψ 0 - b * B)
  have hden := sub_pos.mpr hcut
  have hD : A ≤ D := by
    apply (le_div_iff₀ hden).mpr
    linarith only [mul_nonneg hA (mul_pos hb hB).le]
  obtain ⟨J, hJ⟩ := exists_nat_gt (b * D / ψ 1)
  have hlarge := (div_lt_iff₀ (hp 1)).mp hJ
  refine ⟨J, max D (A + B * J + 1), lt_of_lt_of_le (by positivity) (le_max_right _ _), ?_⟩
  intro N y x t hJN ht hN henv hwin
  have hx : 0 ≤ x := by
    have h := hwin 0 (Nat.zero_le N)
    simp only [range_zero, sum_empty] at h
    exact nonneg_of_mul_nonneg_right h hb
  have hxD : x ≤ D := by
    by_cases h : x ≤ A
    · exact h.trans hD
    let m := ⌈2 * (x - A) / B⌉₊
    have hmN : m ≤ N := Nat.ceil_le.mpr ((div_le_iff₀ hB).mpr (by linarith only [hN, hA]))
    have hl := (div_le_iff₀ hB).mp (Nat.le_ceil (2 * (x - A) / B))
    have hu : (↑m : ℝ) < 2 * (x - A) / B + 1 :=
      Nat.ceil_lt_add_one (div_nonneg (by linarith) hB.le)
    have hu' := (lt_div_iff₀ hB).mp (by linarith only [hu] :
      (↑m : ℝ) - 1 < 2 * (x - A) / B)
    have hlow := prefix_lower hm hc ht (m := m) (fun i hi ↦ henv i (hi.trans_le hmN))
      (x := x) (by linarith only [hu'])
    have hmul := mul_le_mul_of_nonneg_right (hlow.trans (hwin m hmN)) hB.le
    have hl' := mul_le_mul_of_nonneg_right hl (hp 0).le
    apply (le_div_iff₀ hden).mpr
    linarith only [hl', hmul]
  refine ⟨hx, hxD.trans (le_max_left _ _), le_trans ?_ (le_max_right _ _)⟩
  by_contra! h
  have hlow : (J : ℝ) * ψ 1 ≤ ∑ i ∈ range J, ψ ((y i - x) / t) := by
    rw [← nsmul_eq_mul, ← card_range J, ← sum_const, card_range]
    apply sum_le_sum
    intro i hi
    have hij := mem_range.mp hi
    have hle : (i : ℝ) ≤ J := by exact_mod_cast hij.le
    apply hm
    rw [div_le_iff₀ ht]
    linarith only [h, hx, henv i (hij.trans_le hJN), mul_le_mul_of_nonneg_left hle hB.le]
  exact hlarge.not_ge ((hlow.trans (hwin J hJN)).trans (mul_le_mul_of_nonneg_left hxD hb.le))

/-- In the limiting experiment all ranks are available. The number of
marks used in the comparison can depend on the trial. -/
theorem convex_infinite_window (hp : ∀ z, 0 < ψ z) (hm : Antitone ψ) (hc : ConvexOn ℝ Set.univ ψ)
    (hA : 0 ≤ A) (hB : 0 < B) (hb : 0 < b) (hcut : b * B < 2 * ψ 0) :
    ∃ M : ℝ, 0 < M ∧ ∀ {y : ℕ → ℝ} {x t : ℝ}, 0 < t → (∀ i : ℕ, y i ≤ A + B * i) →
      (∀ m : ℕ, (∑ i ∈ range m, ψ ((y i - x) / t)) ≤ b * x) →
      0 ≤ x ∧ x ≤ M ∧ t ≤ M := by
  obtain ⟨J, M, hM, hwin⟩ := convex_window hp hm hc hA hB hb hcut
  refine ⟨M, hM, ?_⟩
  intro y x t ht henv hsum
  obtain ⟨K, hK⟩ := exists_nat_gt (2 * x / B)
  have hle : 2 * x ≤ B * ((max J K : ℕ) : ℝ) := by
    rw [mul_comm B, ← div_le_iff₀ hB]
    exact hK.le.trans (Nat.cast_le.mpr (le_max_right _ _))
  exact hwin (le_max_left J K) ht hle (fun i _ ↦ henv i) (fun m _ ↦ hsum m)

end Asymptotics.SmoothingGap

end
