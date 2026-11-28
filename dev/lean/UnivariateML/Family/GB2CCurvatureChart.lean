module

public import UnivariateML.Family.GB2CModal
public import UnivariateML.Generic.GB2CCurvature

import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform curvature of the actual GB2 modal potential

## Deviations

The comparison is uniform in the beta-shape ratio on a bounded scaled
distance interval. Bounding the modal curvature itself on every
nonconstant superlevel is a separate requirement.
-/

@[expose] public section

open Real

namespace UnivariateML.GB2CCurvatureChart

private theorem slope_rescale {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    (d : ℝ) :
    (a * p) * (a * q) * (exp (a * d) - 1) / (a * q + a * p * exp (a * d)) =
      (a ^ 2 * p * q / (p + q)) * ((exp (a * d) - 1) / a) /
        (1 - p / (p + q) + p / (p + q) * exp (a * d)) := by
  have hpq := add_pos hp hq
  have he := exp_pos (a * d)
  have hd : 1 - p / (p + q) + p / (p + q) * exp (a * d) =
      (q + p * exp (a * d)) / (p + q) := by
    field_simp [hpq.ne']
    ring
  rw [hd, show a * q + a * p * exp (a * d) = a * (q + p * exp (a * d)) by ring]
  field_simp [ha.ne', hpq.ne', (add_pos hq (mul_pos hp he)).ne']

/-- The second derivative of the modal loss is comparable to its
curvature at the mode, uniformly through both shape-ratio endpoints. -/
theorem modal_curvature_bounds (v : ℝ) {a p q d R : ℝ} (ha : 0 < a) (hp : 0 < p)
    (hq : 0 < q) (hR : |a * d| ≤ R) :
    let m := v + log (p / q) / a
    let U := fun t ↦ GBTGB2.logDensity v a p q m - GBTGB2.logDensity v a p q (m + t)
    let C := a ^ 2 * p * q / (p + q)
    C * exp (-3 * R) ≤ deriv (deriv U) d ∧ deriv (deriv U) d ≤ C * exp (3 * R) := by
  intro m U C
  let r := p / (p + q)
  have hr : 0 ≤ r := (div_pos hp (add_pos hp hq)).le
  have hr' : r ≤ 1 := (div_le_one₀ (add_pos hp hq)).mpr (by linarith)
  have hC : 0 ≤ C := by dsimp [C]; positivity
  have he : deriv U = fun t ↦ C * ((exp (a * t) - 1) / a) /
      (1 - r + r * exp (a * t)) := by
    funext t
    exact (GB2CModal.modal_potential_deriv v ha hp hq t).deriv.trans
      (slope_rescale ha hp hq t)
  rw [he, (GB2CCurvature.potential_slope_deriv (C := C) ha hr hr').deriv]
  obtain ⟨hl, hu⟩ := GB2CCurvature.curvature_factor_bounds hr hr' hR
  exact ⟨mul_le_mul_of_nonneg_left hl hC, mul_le_mul_of_nonneg_left hu hC⟩

/-- With the log cutoff fixed, the nonnegative left and right mean
deviations give the asymmetric-Laplace height bound. This includes
cutoffs with a zero deviation, where the bound is the one-sided value. -/
theorem asymmetric_laplace_height_bound {L R A D : ℝ} (hL : 0 ≤ L) (hR : 0 ≤ R)
    (hS : 0 < sqrt L + sqrt R) (hA : 0 < A) (hD : 0 < D) :
    log (A * D / (A + D)) - A * L - D * R ≤ -1 - 2 * log (sqrt L + sqrt R) := by
  let s := sqrt L + sqrt R
  let K := A * D / (A + D)
  have hAD := add_pos hA hD
  have hK : 0 < K := div_pos (mul_pos hA hD) hAD
  have hsquare : (A + D) * (A * L + D * R) - A * D * s ^ 2 =
      (A * sqrt L - D * sqrt R) ^ 2 := by
    let l := sqrt L
    let r := sqrt R
    change (A + D) * (A * L + D * R) - A * D * (l + r) ^ 2 = (A * l - D * r) ^ 2
    have hl : l ^ 2 = L := sq_sqrt hL
    have hr : r ^ 2 = R := sq_sqrt hR
    rw [← hl, ← hr]
    ring
  have hrate : K * s ^ 2 ≤ A * L + D * R := by
    apply (mul_le_mul_iff_right₀ hAD).mp
    rw [show (A + D) * (K * s ^ 2) = A * D * s ^ 2 by
      dsimp [K]
      field_simp]
    linarith only [hsquare, sq_nonneg (A * sqrt L - D * sqrt R)]
  have ht := log_le_sub_one_of_pos (mul_pos hK (sq_pos_of_pos hS))
  rw [log_mul hK.ne' (sq_pos_of_pos hS).ne', pow_two,
    log_mul hS.ne' hS.ne'] at ht
  change log K - A * L - D * R ≤ -1 - 2 * log s
  linarith only [ht, hrate]

/-- When both deviations are positive, a finite pair of positive rates
achieves the asymmetric-Laplace height bound at the fixed cutoff. -/
theorem asymmetric_laplace_height_attains {L R : ℝ} (hL : 0 < L) (hR : 0 < R) :
    ∃ A > 0, ∃ D > 0,
      log (A * D / (A + D)) - A * L - D * R = -1 - 2 * log (sqrt L + sqrt R) := by
  let l := sqrt L
  let r := sqrt R
  let s := l + r
  have hl : 0 < l := sqrt_pos.mpr hL
  have hr : 0 < r := sqrt_pos.mpr hR
  have hs : 0 < s := add_pos hl hr
  let A := (l * s)⁻¹
  let D := (r * s)⁻¹
  have hA : 0 < A := inv_pos.mpr (mul_pos hl hs)
  have hD : 0 < D := inv_pos.mpr (mul_pos hr hs)
  refine ⟨A, hA, D, hD, ?_⟩
  have hK : A * D / (A + D) = (s ^ 2)⁻¹ := by
    apply (div_eq_iff (add_pos hA hD).ne').mpr
    dsimp [A, D]
    field_simp [hl.ne', hr.ne', hs.ne']
    dsimp [s]
    ring
  have hval : A * L + D * R = 1 := by
    have he₁ : l ^ 2 = L := sq_sqrt hL.le
    have he₂ : r ^ 2 = R := sq_sqrt hR.le
    rw [← he₁, ← he₂]
    dsimp [A, D]
    field_simp [hl.ne', hr.ne', hs.ne']
    dsimp [s]
  rw [hK, log_inv, pow_two, log_mul hs.ne' hs.ne']
  change -(log s + log s) - A * L - D * R = -1 - 2 * log s
  linarith

end UnivariateML.GB2CCurvatureChart
end
