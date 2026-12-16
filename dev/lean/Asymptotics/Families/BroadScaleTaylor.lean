module

public import Asymptotics.Families.BroadScale
public import Asymptotics.Local.Uniform

set_option linter.style.header false

/-!
# Quadratic expansion in broad log scale

Subtract the linear score term and add the information quadratic. On the
segment from zero to the trial log scale, the mean value inequality first
controls the derivative of the resulting remainder and then its value.

## Deviations

This is a deterministic bound for positive observations at fixed shape.
The uniform curvature error is an explicit hypothesis.
-/

public section

open Set MeasureTheory

namespace Asymptotics.ThinEdge

theorem ScaleLoss.taylor {ν : Measure ℝ} {φ : ℝ → ℝ} {S J : ℝ → ℝ → ℝ} {I : ℝ}
    (h : ScaleLoss ν φ S J I) {n : ℕ} (x : Fin n → ℝ) (hx : ∀ i, 0 < x i)
    {ε δ : ℝ} (hε : 0 < ε) (hb : ∀ r : ℝ, |r| < δ → |(∑ i, J (x i) r) - n * I| ≤ ε * n)
    {t : ℝ} (ht : |t| < δ) :
    |(∑ i, (scaleLog φ (x i) t - scaleLog φ (x i) 0)) -
      t * (∑ i, S (x i) 0) + n * I * t ^ 2 / 2| ≤ ε * n * t ^ 2 := by
  let F (r : ℝ) := ∑ i, scaleLog φ (x i) r
  let G (r : ℝ) := ∑ i, S (x i) r
  let R (r : ℝ) := F r - r * G 0 + n * I * r ^ 2 / 2
  let D (r : ℝ) := G r - G 0 + n * I * r
  have hR (r : ℝ) : HasDerivAt R (D r) r := by
    have hf : HasDerivAt F (G r) r :=
      HasDerivAt.fun_sum fun i _ ↦ h.score (x i) (hx i) r
    apply ((hf.sub ((hasDerivAt_id' r).mul_const (G 0))).add
      ((((hasDerivAt_id' r).pow 2).const_mul (n * I)).div_const 2)).congr_deriv
    unfold D
    ring
  have hD (r : ℝ) : HasDerivAt D (n * I - ∑ i, J (x i) r) r := by
    have hg : HasDerivAt G (∑ i, -J (x i) r) r :=
      HasDerivAt.fun_sum fun i _ ↦ h.curvature (x i) (hx i) r
    apply ((hg.sub_const (G 0)).add ((hasDerivAt_id' r).const_mul (n * I))).congr_deriv
    rw [Finset.sum_neg_distrib]
    ring
  let K := Icc (-|t|) |t|
  have hK : Convex ℝ K := convex_Icc _ _
  have h0 : (0 : ℝ) ∈ K := abs_le.mp (by simp)
  have hbound (r : ℝ) (hr : r ∈ K) : ‖n * I - ∑ i, J (x i) r‖ ≤ ε * n := by
    rw [Real.norm_eq_abs, abs_sub_comm]
    exact hb r ((abs_le.mpr hr).trans_lt ht)
  have hsmall (r : ℝ) (hr : r ∈ K) : ‖D r‖ ≤ ε * n * |t| := by
    have hm := hK.norm_image_sub_le_of_norm_hasDerivWithin_le
      (fun y _ ↦ (hD y).hasDerivWithinAt) hbound h0 hr
    rw [show D 0 = 0 by simp [D], sub_zero, sub_zero, Real.norm_eq_abs r] at hm
    exact hm.trans (mul_le_mul_of_nonneg_left (abs_le.mpr hr) (by positivity))
  have hm := hK.norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun r _ ↦ (hR r).hasDerivWithinAt) hsmall h0 (show t ∈ K from abs_le.mp le_rfl)
  rw [show R 0 = F 0 by simp [R], sub_zero, Real.norm_eq_abs, Real.norm_eq_abs,
    mul_assoc (ε * n), ← sq, sq_abs] at hm
  rw [Finset.sum_sub_distrib]
  convert hm using 2
  unfold R F G
  ring

end Asymptotics.ThinEdge

end
