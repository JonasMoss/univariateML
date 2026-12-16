module

public import Asymptotics.Families.TukeyCurvature
public import Asymptotics.Families.TukeySeamBounds

set_option linter.style.header false

/-!
# First and second Tukey quantile flux bounds

After extracting one power of the shorter tail, a common envelope bounds
the first flux and its square bounds the mixed second flux. The exponent
can be chosen uniformly over shapes with a common upper bound.

## Deviations

Both estimates are pointwise in the probability coordinate. Their
coefficients retain the physical scale and the two directions.
-/

public section

open Real Set

namespace Asymptotics.TukeyLambdaRegular.Seam

theorem flux_pair_bound {p : V} {u : ℝ} (hs : 0 < p 1) (v w : V)
    (hu : u ∈ Ioo (0 : ℝ) 1) {b : ℝ} (hb : max (p 2) 0 ≤ b) :
    let m := min u (1 - u)
    let E := m ^ (-b) * (1 + (|log u| + |log (1 - u)|) ^ 2)
    |flux p v u| ≤ fluxConstant p v * m * E ∧
      |flux₂ p v w u| ≤
        ((|v 1 * w 2 + w 1 * v 2| + |p 1 * v 2 * w 2|) / p 1) * m * E ^ 2 := by
  intro m E
  let L := |log u| + |log (1 - u)|
  have hm : 0 < m := lt_min hu.1 (sub_pos.mpr hu.2)
  have hm' : m ≤ 1 := (min_le_left _ _).trans hu.2.le
  have hpow : m ^ (1 - max (p 2) 0) ≤ m * m ^ (-b) := by
    rw [show m * m ^ (-b) = m ^ (1 + -b) by rw [rpow_add hm, rpow_one]]
    exact rpow_le_rpow_of_exponent_ge hm hm' (by linarith)
  constructor
  · have hc : 0 ≤ fluxConstant p v := by unfold fluxConstant; positivity
    calc
      _ ≤ fluxConstant p v * m ^ (1 - max (p 2) 0) * (1 + L ^ 2) :=
        flux_bound_explicit hs v hu
      _ ≤ fluxConstant p v * (m * m ^ (-b)) * (1 + L ^ 2) := by gcongr
      _ = _ := by unfold E L; ring
  let B := max (-p 2) 0
  have hB : 0 ≤ B := le_max_right _ _
  have hj (i : ℕ) := jet_bound hu hB (show -B ≤ p 2 by
    unfold B
    linarith [le_max_left (-p 2) 0]) i
  have hL : 0 ≤ L := by unfold L; positivity
  have hL₁ : 1 ≤ 1 + L ^ 2 := le_add_of_nonneg_right (sq_nonneg _)
  have hL₂ : L ^ 2 ≤ (1 + L ^ 2) ^ 2 := by nlinarith [sq_nonneg (L ^ 2)]
  have hL₃ : L ^ 3 ≤ (1 + L ^ 2) ^ 2 := by
    calc
      _ = L ^ 2 * L := by ring
      _ ≤ (1 + L ^ 2) * (1 + L ^ 2) :=
        mul_le_mul (le_add_of_nonneg_left zero_le_one)
          (by nlinarith [sq_nonneg (L - 1)]) hL (zero_le_one.trans hL₁)
      _ = _ := (sq _).symm
  let D := |v 1 * w 2 + w 1 * v 2| + |p 1 * v 2 * w 2|
  have hD : 0 ≤ D := by unfold D; positivity
  have hnum :
      |(v 1 * w 2 + w 1 * v 2) * jet 1 (p 2) u + p 1 * v 2 * w 2 * jet 2 (p 2) u| ≤
        D * (m ^ (-B) * (1 + L ^ 2) ^ 2) := by
    apply (abs_add_le _ _).trans
    unfold D
    rw [abs_mul, abs_mul (p 1 * v 2 * w 2), add_mul]
    have hmB : 0 ≤ m ^ (-B) := by positivity
    exact add_le_add (mul_le_mul_of_nonneg_left
      ((hj 1).trans (mul_le_mul_of_nonneg_left hL₂ hmB)) (abs_nonneg _))
      (mul_le_mul_of_nonneg_left
        ((hj 2).trans (mul_le_mul_of_nonneg_left hL₃ hmB)) (abs_nonneg _))
  have htail : m ^ (-B) * m ^ (1 - p 2) ≤ m * (m ^ (-b)) ^ 2 := by
    have he : -B + (1 - p 2) = 1 - max (p 2) 0 := by
      unfold B
      rcases le_total 0 (p 2) with h|h
      · rw [max_eq_left h, max_eq_right (neg_nonpos.mpr h)]; ring
      · rw [max_eq_right h, max_eq_left (neg_nonneg.mpr h)]; ring
    rw [← rpow_add hm, he]
    have h1 := one_le_rpow_of_pos_of_le_one_of_nonpos hm hm'
      (neg_nonpos.mpr ((le_max_right _ _).trans hb))
    exact hpow.trans (mul_le_mul_of_nonneg_left (by nlinarith) hm.le)
  have hJ := jac_pos (l := p 2) hu
  rw [flux₂, abs_div, abs_mul (p 1), abs_of_pos hs, abs_of_pos hJ, ← div_div,
    div_eq_mul_inv _ (jac (p 2) u)]
  calc
    _ ≤ D * (m ^ (-B) * (1 + L ^ 2) ^ 2) / p 1 * m ^ (1 - p 2) :=
      mul_le_mul (div_le_div_of_nonneg_right hnum hs.le) (slope_inv_bound hu _)
        (by positivity) (by positivity)
    _ = D / p 1 * (m ^ (-B) * m ^ (1 - p 2)) * (1 + L ^ 2) ^ 2 := by ring
    _ ≤ D / p 1 * (m * (m ^ (-b)) ^ 2) * (1 + L ^ 2) ^ 2 := by gcongr
    _ = _ := by unfold E L D; ring

end Asymptotics.TukeyLambdaRegular.Seam

end
