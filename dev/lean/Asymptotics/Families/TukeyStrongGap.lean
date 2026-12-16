module

public import Asymptotics.Families.TukeyStrongWindow
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# A quadratic bound for near maximizers of the Tukey likelihood

The segment from the exact fit to any fit within one total log unit stays
inside the smooth window. Adding a quadratic correction to the log likelihood
along the segment makes its derivative nonpositive by the score comparison.

## Deviations

The bound is deterministic under the strong window hypotheses. The slack
measures the total log likelihood difference, without division by sample size.
-/

public section

open Real Set
open scoped InnerProductSpace

namespace Asymptotics.TukeyLambdaRegular.Seam

variable {n : ℕ} {x : Fin n → ℝ} {D : Set V} {p q z : V} {r c δ : ℝ}

theorem SmoothWindow.sum_coe (hw : SmoothWindow p D r x) (hq : ‖q - p‖ ≤ r) :
    (∑ i, logE (x i) q) = ((∑ i, log (density (x i) q) : ℝ) : EReal) := by
  refine (Finset.sum_congr rfl (fun i _ ↦ ?_)).trans
    (map_sum Real.toERealAddHom (fun i ↦ log (density (x i) q)) Finset.univ).symm
  exact ite_eq_right (hw.analytic hq i).1.ne'

theorem SmoothWindow.sum_derivative (hw : SmoothWindow p D r x) (hq : ‖q - p‖ ≤ r) :
    HasFDerivAt (fun y ↦ ∑ i, log (density (x i) y)) (innerSL ℝ (∑ i, gradient q (x i))) q := by
  obtain ⟨hs, hl⟩ := hw.regular q hq
  rw [map_sum]
  apply HasFDerivAt.fun_sum (A := fun i y ↦ log (density (x i) y))
  intro i _
  obtain ⟨u, hu, he⟩ := hw.interior hq i
  rw [← he]
  exact log_fderiv_physical hs (by linarith) hu

theorem StrongWindow.gap (hw : StrongWindow p D r c x) (hp : p ∈ D)
    (hc : Convex ℝ D) (hm : Maximizer D x q) (hz : z ∈ D)
    (hn : 0 < n) (hd : δ ≤ 1)
    (h : (∑ i, logE (x i) q) ≤ (∑ i, logE (x i) z) + (δ : EReal)) :
    c / 2 * (Real.sqrt (n : ℝ) * ‖z - q‖) ^ 2 ≤ δ := by
  have hq := (hw.max_inside hp hm).le
  have hz' : ‖z - p‖ ≤ r := by
    refine (hw.inside z hz ((hm.2 hp).trans (h.trans (add_le_add le_rfl ?_)))).le
    exact_mod_cast hd
  rw [hw.sum_coe hq, hw.sum_coe hz', ← EReal.coe_add, EReal.coe_le_coe_iff] at h
  let y (t : ℝ) := q + t • (z - q)
  have seg (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) :
      y t ∈ D ∧ ‖y t - p‖ ≤ r := by
    have hy : y t = (1 - t) • q + t • z := by unfold y; module
    have hball (v : V) : v ∈ Metric.closedBall p r ↔ ‖v - p‖ ≤ r := by
      rw [Metric.mem_closedBall, dist_eq_norm]
    rw [hy, ← hball]
    exact (hc.inter (convex_closedBall p r)) ⟨hm.1, (hball q).mpr hq⟩
      ⟨hz, (hball z).mpr hz'⟩ (sub_nonneg.mpr ht.2) ht.1 (sub_add_cancel _ _)
  let A := (n : ℝ) * c / 2 * ‖z - q‖ ^ 2
  let F (t : ℝ) := (∑ i, log (density (x i) (y t))) + A * t ^ 2
  let F' (t : ℝ) := ⟪∑ i, gradient (y t) (x i), z - q⟫_ℝ + A * (2 * t)
  have hF (t : ℝ) (ht : t ∈ Icc (0 : ℝ) 1) : HasDerivAt F (F' t) t := by
    have hy : HasDerivAt y (z - q) t := by
      simpa [y] using ((hasDerivAt_id' t).smul_const (z - q)).const_add q
    have hL := (hw.sum_derivative (seg t ht).2).comp_hasDerivAt t hy
    have hA : HasDerivAt (fun s ↦ A * s ^ 2) (A * (2 * t)) t := by
      simpa using ((hasDerivAt_id' t).pow 2).const_mul A
    exact hL.add hA
  obtain ⟨t, ht, he⟩ := exists_hasDerivAt_eq_slope (f := F) (f' := F') zero_lt_one
    (fun t ht ↦ (hF t ht).continuousAt.continuousWithinAt)
    (fun t ht ↦ hF t (Ioo_subset_Icc_self ht))
  obtain ⟨htD, htr⟩ := seg t (Ioo_subset_Icc_self ht)
  have hcmp := hw.comparison hp hc hm htD htr
  have hdiff : q - y t = -(t • (z - q)) := by unfold y; abel
  rw [hdiff, norm_neg, norm_smul, Real.norm_eq_abs, abs_of_pos ht.1,
    inner_neg_right, real_inner_smul_right, averageScore, real_inner_smul_left] at hcmp
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have ht' := ht.1
  have hslope : F' t ≤ 0 := by
    unfold F' A
    field_simp at hcmp
    linarith only [hcmp]
  rw [he] at hslope
  simp only [F, y, one_smul, add_sub_cancel, zero_smul, add_zero, one_pow, mul_one,
    zero_pow (by decide : (2 : ℕ) ≠ 0), mul_zero, sub_zero, div_one] at hslope
  rw [mul_pow, Real.sq_sqrt (by positivity)]
  unfold A at hslope
  linarith only [h, hslope]

end Asymptotics.TukeyLambdaRegular.Seam

end
