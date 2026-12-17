module

public import Asymptotics.Basic.SmoothingGapWindow
public import Asymptotics.Families.LeftEMGEdgeGap
import Mathlib.Analysis.Complex.ExponentialBounds

set_option linter.style.header false

/-! # Confinement for a Gaussian-smoothed interval

Average the left and right marks of equal rank. Convexity transfers the
prefix bounds to a single edge with the mean displacement. This controls
the sum of the displacements and the width. A zero mark at the larger
displacement controls that displacement separately and excludes vanishing
width, even if the opposite displacement is negative.

## Deviations

This deterministic lemma assumes the affine rank envelopes and the
competitive prefix inequalities. It uses only the specified early ranks.
-/

public section

open Finset Real

namespace Asymptotics.BhattWindow

open LeftEMGEdgeRace

private theorem cutoff : (11 / 10 : ℝ) * (6 / 5) < 2 * loss 0 := by
  rw [loss_zero]
  linarith only [log_two_gt_d9]

private theorem average (m : ℕ) (dL dR t : ℝ) (yL yR : ℕ → ℝ)
    (hs : (∑ i ∈ range m, loss ((yL i - dL) / t)) +
      (∑ i ∈ range m, loss ((yR i - dR) / t)) ≤ 11 / 10 * (dL + dR)) :
    (∑ i ∈ range m, loss (((yL i + yR i) / 2 - (dL + dR) / 2) / t)) ≤
      11 / 10 * ((dL + dR) / 2) := by
  calc
    _ ≤ ∑ i ∈ range m, (1 / 2 * loss ((yL i - dL) / t) +
        1 / 2 * loss ((yR i - dR) / t)) := by
      refine sum_le_sum fun i _ ↦ ?_
      rw [show ((yL i + yR i) / 2 - (dL + dR) / 2) / t =
        1 / 2 * ((yL i - dL) / t) + 1 / 2 * ((yR i - dR) / t) by ring]
      exact loss_convex.2 (Set.mem_univ _) (Set.mem_univ _)
        (by norm_num : (0 : ℝ) ≤ 1 / 2) (by norm_num : (0 : ℝ) ≤ 1 / 2) (by norm_num)
    _ ≤ _ := by
      rw [sum_add_distrib, ← mul_sum, ← mul_sum]
      linarith only [hs]

/-- A common window for all competitive pairs, independent of the number
of marks available once the minimum prefix length has been reached. -/
theorem window {A : ℝ} (hA : 0 ≤ A) :
    ∃ J : ℕ, ∃ M ε : ℝ, 0 < M ∧ 0 < ε ∧
      ∀ (N : ℕ) (dL dR t : ℝ) (yL yR : ℕ → ℝ), J ≤ N → 0 < t →
        (∀ i < N, yL i ≤ A + 6 / 5 * i) → (∀ i < N, yR i ≤ A + 6 / 5 * i) →
        ((dR ≤ dL ∧ yL 0 = 0) ∨ (dL ≤ dR ∧ yR 0 = 0)) →
        (∀ m ≤ N, (∑ i ∈ range m, loss ((yL i - dL) / t)) +
          (∑ i ∈ range m, loss ((yR i - dR) / t)) ≤ 11 / 10 * (dL + dR)) →
        (dL + dR) / 2 ≤ N / 4 → |dL| ≤ M ∧ |dR| ≤ M ∧ ε ≤ t ∧ t ≤ M := by
  obtain ⟨J, M, hM, hwin⟩ := SmoothingGap.convex_window loss_pos loss_antitone
    loss_convex hA (by norm_num) (by norm_num) cutoff
  obtain ⟨c, hc, hlin⟩ := loss_linear
  let B := (11 / 5 * M * M) / c
  refine ⟨J + 1, max M B, c / (11 / 5), lt_max_of_lt_left hM, by positivity, ?_⟩
  intro N dL dR t yL yR hN ht hL hR hfirst hs hcut
  have hsize : 2 * ((dL + dR) / 2) ≤ 6 / 5 * N := by
    linarith only [hcut, Nat.cast_nonneg (α := ℝ) N]
  obtain ⟨hpos, hsum, htM⟩ := hwin (y := fun i ↦ (yL i + yR i) / 2)
    (by omega : J ≤ N) ht hsize
    (fun i hi ↦ by linarith only [hL i hi, hR i hi])
    (fun m hm ↦ average m dL dR t yL yR (hs m hm))
  let d := max dL dR
  have hpay : loss (-d / t) ≤ 11 / 10 * (dL + dR) := by
    have h := hs 1 (by omega)
    rw [sum_range_one, sum_range_one] at h
    unfold d
    rcases hfirst with ⟨he, hz⟩ | ⟨he, hz⟩
    · rw [max_eq_left he]
      rw [hz, zero_sub] at h
      exact (le_add_of_nonneg_right (loss_nonneg _)).trans h
    · rw [max_eq_right he]
      rw [hz, zero_sub] at h
      exact (le_add_of_nonneg_left (loss_nonneg _)).trans h
  have hLd : dL ≤ d := le_max_left _ _
  have hRd : dR ≤ d := le_max_right _ _
  have hd : 0 < d := by linarith only [hLd, hRd, loss_pos (-d / t), hpay]
  have h := hlin (d / t) (by positivity)
  rw [← neg_div, ← mul_div_assoc] at h
  have hbound := (div_le_iff₀ ht).mp (h.trans hpay)
  have hdB : d ≤ B := by
    apply (le_div_iff₀' hc).mpr
    exact hbound.trans (mul_le_mul (by linarith only [hsum]) htM ht.le (by positivity))
  have hwidth : c / (11 / 5) ≤ t := by
    apply (div_le_iff₀ (by norm_num : (0 : ℝ) < 11 / 5)).mpr
    apply le_of_mul_le_mul_right _ hd
    linarith only [hbound, mul_le_mul_of_nonneg_right hLd ht.le,
      mul_le_mul_of_nonneg_right hRd ht.le]
  have hd' := hdB.trans (le_max_right M B)
  exact ⟨abs_le.mpr ⟨by linarith only [hpos, hRd, hd'], hLd.trans hd'⟩,
    abs_le.mpr ⟨by linarith only [hpos, hLd, hd'], hRd.trans hd'⟩,
    hwidth, htM.trans (le_max_left _ _)⟩

end Asymptotics.BhattWindow

end
