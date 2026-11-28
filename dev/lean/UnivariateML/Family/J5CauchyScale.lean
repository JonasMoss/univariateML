module

public import UnivariateML.Family.AE7Student
public import UnivariateML.Family.Cauchy

import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section

open Set Real MeasureTheory

namespace UnivariateML.Cauchy

private theorem j5_student_shift {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    TDist.logLik x m 1 s = logLik x m s + n * (TDist.logNormalizer 1 + log π) := by
  have h (y : ℝ) :
      TDist.logNormalizer 1 - log s - (1 + 1) / 2 * log (1 + (y - m)^2 / (1 * s^2)) =
        logDensity m s y + (TDist.logNormalizer 1 + log π) := by
    have hd : 0 < (y - m)^2 + s^2 := by positivity
    have hr : 1 + (y - m)^2 / (1 * s^2) = ((y - m)^2 + s^2) / s^2 := by
      field_simp
      ring
    rw [hr, log_div hd.ne' (by positivity), log_pow, logDensity,
      show (m - y)^2 + s^2 = (y - m)^2 + s^2 by ring]
    ring
  unfold TDist.logLik logLik
  simp_rw [h]
  simp [Finset.sum_add_distrib, mul_add]

private theorem j5_student_argmax {n : ℕ} (y : Fin n → ℝ) {s : ℝ} (hs : 0 < s) (m : ℝ) :
    IsMaxOn (fun u ↦ TDist.logLik y u 1 s) univ m ↔
      IsMaxOn (fun u ↦ logLik y u s) univ m := by
  simp only [isMaxOn_iff, j5_student_shift y _ hs, add_le_add_iff_right]

/-- Atlas Cauchy, scale, uniqueness. At fixed counts and scale the fit is
almost everywhere unique on the three-or-more-level chart. A finite
cleared-score polynomial and comparison of products give the argmax.
One or two levels have an exact rule, including the balanced reflected
pair above the half-gap threshold. -/
theorem j5_heldScale_argmax {n : ℕ} (hn : 0 < n) {s : ℝ} (hs : 0 < s)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, 3 ≤ (Finset.univ.image x).card →
      ∃! m, IsMaxOn (fun u ↦ logLik (AE7Student.expanded w x) u s) univ m) ∧
    (∀ x : Fin n → ℝ,
      let y := AE7Student.expanded w x
      let P := Student2LocationScore.locationNumerator y (s^2)
      let R := {m : ℝ | P.IsRoot m}
      let K := fun m ↦ ∏ i, ((m - y i)^2 + s^2)
      P ≠ 0 ∧ R.Finite ∧ R.Nonempty ∧
        ∀ m, IsMaxOn (fun u ↦ logLik y u s) univ m ↔
          m ∈ R ∧ ∀ u ∈ R, K m ≤ K u) ∧
    (∀ x : Fin n → ℝ, ∀ b c : ℝ, b < c → (∀ i, x i = b ∨ x i = c) →
      let y := AE7Student.expanded w x
      let h := (c - b) / 2
      let k := multiplicity y b
      let l := multiplicity y c
      let best := fun m ↦ IsMaxOn (fun u ↦ logLik y u s) univ m
      ((k = l ∧ s^2 < h^2) →
        ∀ m, best m ↔ m = b + h + sqrt (h^2 - s^2) ∨ m = b + h - sqrt (h^2 - s^2)) ∧
      (¬ (k = l ∧ s^2 < h^2) → ∃! m, best m) ∧
      (k = 0 → ∀ m, best m ↔ m = c) ∧ (l = 0 → ∀ m, best m ↔ m = b)) ∧
    (∀ m, IsMaxOn (fun u ↦ logLik ![-5, 5] u 3) univ m ↔
      m = 4 ∨ m = -4) := by
  obtain ⟨hae, hroots, hsmall, hwitness⟩ :=
    AE7Student.lst_df_sigma (v := 1) one_pos hs w hw hn
  exact ⟨by simpa only [j5_student_argmax _ hs] using hae,
    by simpa only [one_mul, j5_student_argmax _ hs] using hroots,
    by simpa only [one_mul, TDist.multiplicity, multiplicity,
      j5_student_argmax _ hs] using hsmall,
    by simpa only [j5_student_argmax _ (by norm_num : (0 : ℝ) < 3)] using hwitness⟩

end UnivariateML.Cauchy

end
