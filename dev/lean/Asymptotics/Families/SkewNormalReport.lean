module

public import Asymptotics.Families.SkewNormalChart

set_option linter.style.header false

/-! # From the skew-normal smoothing chart to physical coordinates

The squared scale satisfies an exact profile identity. Besides recovering
the Gaussian scale fluctuation it reveals a smaller correction driven by
the same location displacement as the edge estimator.

## Deviations

The map is extended continuously by flooring the reconstructed squared
scale and truncating negative transition widths in the denominator. Both
extensions are inactive on the sample event in `finish_eq`. The slant
coordinate is compactified, with the hard endpoint at one.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.SkewNormalReport
open HalfNormalSelectionConfine (V D)
open HalfNormalSelectionRate (c c_pos transition transition_nonneg)
open LeftEMGEdgeWindow (Point)

/-- Displacement and width, hard decision, first depth and gain,
first moment and reciprocal square root of sample size, bulk score. -/
abbrev Raw := ((Point × ℝ) × (ℝ × ℝ) × (ℝ × ℝ)) × ℝ

abbrev Report := ℝ × ℝ × ℝ × ℝ × ℝ × ℝ × ℝ × ℝ × ℝ × ℝ

/-- Location, scale, compactified slant, squared scale correction,
squared scale fluctuation, first depth, displacement, transition width,
log likelihood gain and hard decision, all in local units. -/
noncomputable def physical (b : ℝ) (n : ℕ) (m u g i : ℝ) (q : V) : Report :=
  (n * q 0, sqrt n * (q 1 - b), n * (1 - q 2), n * ((q 1)^2 - u),
    sqrt n * ((q 1)^2 - b^2), n * c b * m, n * c b * (q 0 - m),
    n * c b * transition q, g, i)

noncomputable def finish (b : ℝ) (z : Raw) : Report :=
  let p := z.1.1.1
  let i := z.1.1.2
  let y := z.1.2.1.1
  let g := z.1.2.1.2
  let a := z.1.2.2.1
  let h := z.1.2.2.2
  let w := z.2
  let L := (y+p.1) / c b
  let C := L * (L * h^2 - 2*a)
  let B := w + C*h
  let r := sqrt (max (b^2/8) (b^2 + B*h))
  (L, B/(r+b), p.2/(c b*r + max p.2 0 * h^2), C, B, y, p.1, p.2, g, i)

variable {b : ℝ} {n : ℕ}

theorem finish_cont (hb : 0 < b) : Continuous (finish b) := by
  have hc := c_pos hb
  have hr (x : ℝ) : 0 < sqrt (max (b^2/8) x) :=
    sqrt_pos.mpr (lt_of_lt_of_le (by positivity : (0:ℝ) < b^2/8) (le_max_left _ _))
  have ht (x t h : ℝ) : c b * sqrt (max (b^2/8) x) + max t 0 * h^2 ≠ 0 :=
    (add_pos_of_pos_of_nonneg (mul_pos hc (hr x))
      (mul_nonneg (le_max_right _ _) (sq_nonneg _))).ne'
  have hw (x : ℝ) : sqrt (max (b^2/8) x) + b ≠ 0 := (add_pos (hr x) hb).ne'
  unfold finish
  dsimp only
  fun_prop (disch := first | exact hc.ne' | exact fun _ ↦ ht _ _ _ | exact fun _ ↦ hw _)

private theorem slant {q : V} (hb : 0 < b) (hn : 0 < n) (hq : q ∈ D) (hs : 0 < q 2) :
    n * c b * transition q /
      (c b * q 1 + max (n * c b * transition q) 0 * (sqrt n)⁻¹ ^ 2) =
      n * (1 - q 2) := by
  have hN : 0 < (n:ℝ) := by positivity
  have hc := c_pos hb
  have hr := hq.1
  have ht := transition_nonneg hq hs
  rw [max_eq_left (by positivity), inv_pow, sq_sqrt hN.le]
  apply (div_eq_iff (by positivity : c b * q 1 + n * c b * transition q * (n:ℝ)⁻¹ ≠ 0)).mpr
  unfold transition
  field_simp
  ring

theorem finish_eq (hb : 0 < b) (hn : 0 < n) {q : V} (hq : q ∈ D) (hs : 0 < q 2)
    {m a u g i : ℝ} (hv : b ^ 2 / 8 ≤ u - a ^ 2)
    (he : (q 1) ^ 2 - u = -2 * q 0 * a + (q 0) ^ 2) :
    finish b (((((n:ℝ)*c b*(q 0-m), n*c b*transition q),i),
      (n*c b*m,g),(a,(sqrt n)⁻¹)),sqrt n*(u-b^2)) = physical b n m u g i q := by
  have hN : 0 < (n:ℝ) := by positivity
  have hS := sqrt_pos.mpr hN
  have hc := c_pos hb
  have hr := hq.1
  have hL : ((n:ℝ)*c b*m + n*c b*(q 0-m))/c b = n*q 0 := by field_simp; ring
  have hC : n*q 0 * (n*q 0*(sqrt n)⁻¹^2 - 2*a) = n*((q 1)^2-u) := by
    rw [inv_pow, sq_sqrt hN.le, he]
    field_simp
    ring
  have hB : sqrt n*(u-b^2) + n*((q 1)^2-u)*(sqrt n)⁻¹ = sqrt n*((q 1)^2-b^2) := by
    field_simp
    rw [sq_sqrt hN.le]
    ring
  have hR : sqrt (max (b^2/8) (b^2 + sqrt n*((q 1)^2-b^2)*(sqrt n)⁻¹)) = q 1 := by
    have hl : b^2/8 ≤ (q 1)^2 := by nlinarith [sq_nonneg (a-q 0)]
    rw [show b^2 + sqrt n*((q 1)^2-b^2)*(sqrt n)⁻¹ = (q 1)^2 by field_simp; ring,
      max_eq_right hl, sqrt_sq hr.le]
  have hW : sqrt n*((q 1)^2-b^2)/(q 1+b) = sqrt n*(q 1-b) := by
    field_simp
    ring
  simp only [finish, physical, hL, hC, hB, hR, hW, slant hb hn hq hs]

theorem finish_limit (hb : 0 < b) (d t i y g z : ℝ) :
    finish b ((((d,t),i),(y,g),(HalfNormalProfileRate.m (sqrt 2*b),0)),z) =
      ((y+d)/c b,z/(2*b),t/(c b*b),-2*b^2*(y+d),z,y,d,t,g,i) := by
  have hM : max (b^2/8) (b^2) = b^2 := max_eq_right (by nlinarith [sq_nonneg b])
  have hc := c_pos hb
  have hE : HalfNormalProfileRate.m (sqrt 2*b) = c b*b^2 := by
    unfold c
    field_simp
  have hC : (y+d)/c b * (0 - 2*HalfNormalProfileRate.m (sqrt 2*b)) = -2*b^2*(y+d) := by
    rw [hE]
    field_simp
    ring
  simp only [finish, zero_pow (by decide : 2 ≠ 0), mul_zero, add_zero, hM, sqrt_sq hb.le,
    ← two_mul b, hC]

end Asymptotics.SkewNormalReport
