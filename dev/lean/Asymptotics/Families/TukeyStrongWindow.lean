module

public import Asymptotics.Families.TukeyWindowFits

set_option linter.style.header false

/-! # Tukey maximizers in a window of strong concavity

A common lower bound on the negative score slope makes the variational
inequality stable. It gives uniqueness of the global fit and bounds
the estimation error by the norm of the average score at truth.

## Deviations

These are deterministic implications of the window conditions. The
existence of a maximizer and the strong slope bound are inputs.
-/

@[expose] public section

open Set Real
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

noncomputable def averageScore {n : ℕ} (x : Fin n → ℝ) (q : V) :=
  (n : ℝ)⁻¹ • ∑ i, gradient q (x i)

structure StrongWindow {n : ℕ} (p : V) (D : Set V) (r c : ℝ) (x : Fin n → ℝ) :
    Prop extends SmoothWindow p D r x where
  pos : 0 < c
  strong : ∀ q : V, ‖q - p‖ ≤ r → ∀ z : V, ‖z - p‖ ≤ r →
    c * ‖q - z‖ ^ 2 ≤ ⟪averageScore x z - averageScore x q, q - z⟫_ℝ

variable {n : ℕ} {p q z : V} {D : Set V} {r c : ℝ} {x : Fin n → ℝ}

theorem SmoothWindow.average_variational (hw : SmoothWindow p D r x)
    (hp : p ∈ D) (hc : Convex ℝ D) (hm : Maximizer D x q) :
    ∀ z ∈ D, ⟪averageScore x q, z - q⟫_ℝ ≤ 0 := by
  intro z hz
  rw [averageScore,real_inner_smul_left]
  exact mul_nonpos_of_nonneg_of_nonpos (by positivity) (hw.variational hp hc hm z hz)

/-- Compare the fit with any feasible reference point in the window. -/
theorem StrongWindow.comparison (hw : StrongWindow p D r c x)
    (hp : p ∈ D) (hc : Convex ℝ D) (hm : Maximizer D x q)
    (hz : z ∈ D) (hr : ‖z - p‖ ≤ r) :
    c * ‖q - z‖ ^ 2 ≤ ⟪averageScore x z, q - z⟫_ℝ := by
  have hq := hw.average_variational hp hc hm z hz
  rw [←neg_sub q z,inner_neg_right] at hq
  have he := hw.strong q (hw.max_inside hp hm).le z hr
  rw [inner_sub_left] at he
  exact he.trans (sub_le_self _ (neg_nonpos.mp hq))

theorem StrongWindow.unique (hw : StrongWindow p D r c x)
    (hp : p ∈ D) (hc : Convex ℝ D) (hm : Maximizer D x q) (hm' : Maximizer D x z) :
    q = z := by
  have h := (hw.comparison hp hc hm hm'.1 (hw.max_inside hp hm').le).trans
    (hw.average_variational hp hc hm' q hm.1)
  by_contra hne
  exact (not_lt.mpr h) (mul_pos hw.pos (sq_pos_of_pos (norm_sub_pos_iff.mpr hne)))

theorem StrongWindow.rate (hw : StrongWindow p D r c x)
    (hp : p ∈ D) (hc : Convex ℝ D) (hm : Maximizer D x q) :
    c * ‖q - p‖ ≤ ‖averageScore x p‖ := by
  by_cases he : q = p
  · simp [he]
  have hr : ‖p - p‖ ≤ r := by
    simpa using (norm_nonneg (q - p)).trans (hw.max_inside hp hm).le
  apply le_of_mul_le_mul_right _ (norm_sub_pos_iff.mpr he)
  rw [mul_assoc,←sq]
  exact (hw.comparison hp hc hm hp hr).trans (real_inner_le_norm _ _)

end Asymptotics.TukeyLambdaRegular.Seam
