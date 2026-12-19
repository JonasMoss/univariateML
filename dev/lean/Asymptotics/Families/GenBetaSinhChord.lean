module

public import Asymptotics.Families.GenBetaSinh
import all Asymptotics.Families.GenBetaSinh
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Quadratic support of the generalized beta gamma correction

In squared power the slope is bounded and Lipschitz uniformly over
the positive half-line, with constants proportional to the second and
fourth powers of the observation. The key cancellation in its derivative
is expressed with the same two hyperbolic remainders used for Taylor bounds.

## Deviations

The base power is positive. The trial power can be zero, in either
direction of comparison from the base.
-/

public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaGammaFaceChart
noncomputable section

private def R (x : ℝ) := A x / (x ^ 2 * sinh x)

private def D₁ (x : ℝ) := (3 * B x * sinh x - A x ^ 2) / (x ^ 3 * sinh x ^ 2)

private theorem R_deriv {x : ℝ} (hx : 0 < x) : HasDerivAt R (D₁ x) x := by
  have hs := sinh_pos_iff.mpr hx
  have hp : (x ^ 2 * sinh x) ≠ 0 := by positivity
  convert (deriv_A x).div (((hasDerivAt_id' x).pow 2).mul (hasDerivAt_sinh x)) hp using 1
  · rfl
  simp only [Pi.mul_apply, Pi.pow_apply]
  unfold D₁ B A
  field_simp
  ring

private theorem R_bound {x : ℝ} (hx : 0 < x) : |R x| ≤ 1 := by
  have hs := sinh_pos_iff.mpr hx
  have ha := A_nonneg hx.le
  have hb := B_nonneg hx.le
  unfold B at hb
  unfold R
  rw [abs_of_nonneg (by positivity), div_le_iff₀ (by positivity)]
  linarith only [ha, hb]

private theorem D₁_bound {x : ℝ} (hx : 0 < x) : |D₁ x| ≤ x := by
  have hs := sinh_pos_iff.mpr hx
  have ha := A_nonneg hx.le
  have hb := B_nonneg hx.le
  have hc := C_nonneg hx.le
  have ha' : A x ^ 2 ≤ (x ^ 2 / 3 * sinh x) ^ 2 :=
    pow_le_pow_left₀ ha (sub_nonneg.mp hb) 2
  have hb' := mul_le_mul_of_nonneg_right (sub_nonneg.mp hc) hs.le
  unfold D₁
  rw [abs_div, abs_of_pos (show 0 < x ^ 3 * sinh x ^ 2 by positivity),
    div_le_iff₀ (by positivity), abs_le]
  constructor
  · linarith only [ha', mul_nonneg hb hs.le, sq_nonneg (A x)]
  · linarith only [hb', sq_nonneg (A x), show 0 ≤ x ^ 4 * sinh x ^ 2 by positivity]

private def F (s : ℝ) := correction (√s)
private def G (s : ℝ) := R (√s / 2) / 8

private theorem F_cont : ContinuousOn F (Ici 0) :=
  correction_continuousOn.comp continuous_sqrt.continuousOn (fun _ _ ↦ sqrt_nonneg _)

private theorem F_deriv {s : ℝ} (hs : 0 < s) : HasDerivAt F (G s) s := by
  have hp := sqrt_pos.mpr hs
  have hh := sinh_pos_iff.mpr (half_pos hp)
  convert (corr_deriv hp).comp s (Real.hasDerivAt_sqrt hs.ne') using 1
  · rfl
  unfold G R
  field_simp
  ring

private theorem G_bound {s : ℝ} (hs : 0 < s) : |G s| ≤ 1 := by
  unfold G
  rw [abs_div, abs_of_pos (show (0 : ℝ) < 8 by norm_num)]
  linarith only [R_bound (half_pos (sqrt_pos.mpr hs))]

private theorem G_deriv {s : ℝ} (hs : 0 < s) :
    HasDerivAt G (D₁ (√s / 2) / (32 * √s)) s := by
  convert ((R_deriv (half_pos (sqrt_pos.mpr hs))).comp s
    ((Real.hasDerivAt_sqrt hs.ne').div_const 2)).div_const 8 using 1
  · rfl
  ring

private theorem G_lip {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    |G a - G b| ≤ |a - b| := by
  have hd (x : ℝ) (hx : x ∈ Ioi (0 : ℝ)) := (G_deriv hx).differentiableAt
  have he (x : ℝ) (hx : x ∈ Ioi (0 : ℝ)) : ‖deriv G x‖ ≤ 1 := by
    have hp := Real.sqrt_pos.mpr (show 0 < x from hx)
    rw [(G_deriv hx).deriv, Real.norm_eq_abs, abs_div, abs_of_pos (show 0 < 32 * √x by positivity),
      div_le_iff₀ (by positivity)]
    linarith only [hp, D₁_bound (half_pos hp)]
  simpa only [Real.norm_eq_abs, one_mul] using
    Convex.norm_image_sub_le_of_norm_deriv_le hd he (convex_Ioi _) hb ha

private theorem F_secant {a b : ℝ} (ha : 0 < a) (hb : 0 ≤ b) :
    ∃ z > 0, |z - a| ≤ |b - a| ∧ F b - F a = G z * (b - a) := by
  rcases lt_trichotomy a b with h | rfl | h
  · obtain ⟨z, hz, he⟩ := exists_hasDerivAt_eq_slope F G h
      (F_cont.mono fun _ hy ↦ ha.le.trans hy.1) (fun _ hy ↦ F_deriv (ha.trans hy.1))
    refine ⟨z, ha.trans hz.1, ?_, ((eq_div_iff (sub_pos.mpr h).ne').mp he).symm⟩
    rw [abs_of_pos (sub_pos.mpr hz.1), abs_of_pos (sub_pos.mpr h)]
    exact sub_le_sub hz.2.le le_rfl
  · exact ⟨a, ha, le_rfl, by simp⟩
  obtain ⟨z, hz, he⟩ := exists_hasDerivAt_eq_slope F G h
    (F_cont.mono fun _ hy ↦ hb.trans hy.1) (fun _ hy ↦ F_deriv (hb.trans_lt hy.1))
  refine ⟨z, hb.trans_lt hz.1, ?_, ?_⟩
  · rw [abs_sub_comm z, abs_sub_comm b, abs_of_pos (sub_pos.mpr hz.2),
      abs_of_pos (sub_pos.mpr h)]
    exact sub_le_sub le_rfl hz.1.le
  linarith only [(eq_div_iff (sub_pos.mpr h).ne').mp he]

private theorem F_support {a b : ℝ} (ha : 0 < a) (hb : 0 ≤ b) :
    |F b - F a - G a * (b - a)| ≤ (b - a) ^ 2 ∧ |F b - F a| ≤ |b - a| := by
  obtain ⟨z, hz, hza, he⟩ := F_secant ha hb
  rw [he, ← sub_mul, abs_mul, abs_mul, ← sq_abs (b - a), sq]
  exact ⟨mul_le_mul_of_nonneg_right ((G_lip hz ha).trans hza) (abs_nonneg _),
    mul_le_of_le_one_left (abs_nonneg _) (G_bound hz)⟩

/-- A supporting line in squared power with a global quadratic remainder.
The other end of the chord may lie on the gamma face. -/
theorem correction_support {u : ℝ} (hu : 0 < u) (y : ℝ) :
    ∃ g : ℝ, ∀ t : ℝ, 0 ≤ u + t →
      |correction (√(u + t) * |y|) - correction (√u * |y|) - g * t| ≤ t ^ 2 * y ^ 4 ∧
      |correction (√(u + t) * |y|) - correction (√u * |y|)| ≤ |t| * y ^ 2 := by
  by_cases hy : y = 0
  · refine ⟨0, fun t _ ↦ ?_⟩
    simp [hy]
  refine ⟨G (u * y ^ 2) * y ^ 2, fun t ht ↦ ?_⟩
  have h := F_support (mul_pos hu (sq_pos_of_ne_zero hy)) (mul_nonneg ht (sq_nonneg y))
  unfold F at h
  rw [sqrt_mul ht, sqrt_mul hu.le, sqrt_sq_eq_abs, add_mul, add_sub_cancel_left,
    mul_pow, ← pow_mul, abs_mul, abs_of_nonneg (sq_nonneg y)] at h
  rw [mul_right_comm (G _) (y ^ 2) t, mul_assoc (G _) t]
  exact h

end
end Asymptotics.GenBetaGammaFaceChart
end
