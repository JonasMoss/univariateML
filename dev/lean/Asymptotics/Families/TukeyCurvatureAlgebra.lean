module

public import Asymptotics.Families.TukeyCurvature

set_option linter.style.header false

/-! # Curvature and boundary estimates in Tukey quantile coordinates

Every inverse power of the shorter tail in a probability derivative
is cancelled by a corresponding flux factor. The boundary term retains
one additional factor of the shorter tail.

## Deviations

The estimates are algebraic and assume component bounds with a common
constant. No regularity of the parameter or probability is assumed.
-/

@[expose] public section

namespace Asymptotics.TukeyLambdaRegular.Seam

private theorem add_bound {x X y Y : ℝ} (hx : |x| ≤ X) (hy : |y| ≤ Y) :
    |x + y| ≤ X + Y :=
  (abs_add_le _ _).trans (add_le_add hx hy)

private theorem sub_bound {x X y Y : ℝ} (hx : |x| ≤ X) (hy : |y| ≤ Y) :
    |x - y| ≤ X + Y :=
  (abs_sub _ _).trans (add_le_add hx hy)

private theorem mul_bound {x X y Y : ℝ} (hx : |x| ≤ X) (hy : |y| ≤ Y) :
    |x * y| ≤ X * Y := by
  rw [abs_mul]
  exact mul_le_mul hx hy (abs_nonneg _) ((abs_nonneg _).trans hx)

theorem curvature_algebra {p v w : V} {u M m E : ℝ}
    (hM : 1 ≤ M) (hm : 0 < m) (he : 1 ≤ E)
    (ha : |ratioA p v u| ≤ M * E) (ha' : |ratioA p w u| ≤ M * E)
    (hb : |ratioB p u| ≤ M / m)
    (hc : |ratioC p v u| ≤ M * E / m) (hc' : |ratioC p w u| ≤ M * E / m)
    (hd : |ratioD p u| ≤ M / m ^ 2) (haa : |ratioAA p v w u| ≤ M * E ^ 2)
    (hf : |flux p v u| ≤ M * m * E) (hf' : |flux p w u| ≤ M * m * E)
    (hf₂ : |flux₂ p v w u| ≤ M * m * E ^ 2) :
    |curvature p v w u| ≤ 16 * M ^ 4 * E ^ 2 ∧
    |boundary p v w u| ≤ 16 * M ^ 4 * m * E ^ 2 := by
  have h1 : M ≤ M ^ 4 := by simpa using pow_le_pow_right₀ hM (by decide : 1 ≤ 4)
  have h2 := pow_le_pow_right₀ hM (by decide : 2 ≤ 4)
  have h3 := pow_le_pow_right₀ hM (by decide : 3 ≤ 4)
  have h4 : 0 ≤ M ^ 4 := by positivity
  constructor
  · have htwo : |(2 : ℝ)| ≤ 2 := by norm_num
    have hbb : |ratioB p u ^ 2| ≤ (M / m) ^ 2 := by
      rw [abs_pow]
      exact pow_le_pow_left₀ (abs_nonneg _) hb _
    have h₀ := sub_bound (mul_bound ha ha') haa
    have h₁ := mul_bound (sub_bound hc (mul_bound (mul_bound htwo hb) ha)) hf'
    have h₂ := mul_bound (sub_bound hc' (mul_bound (mul_bound htwo hb) ha')) hf
    have h₃ := mul_bound (mul_bound (sub_bound (mul_bound htwo hbb) hd) hf) hf'
    apply (add_bound (add_bound (add_bound (add_bound h₀ h₁) h₂) h₃) (mul_bound hb hf₂)).trans
    calc
      _ = (2 * M ^ 4 + 5 * M ^ 3 + 4 * M ^ 2 + M) * E ^ 2 := by field_simp; ring
      _ ≤ _ := mul_le_mul_of_nonneg_right (by linarith only [h1,h2,h3,h4]) (sq_nonneg _)
  · have h₀ := add_bound (mul_bound ha hf') (mul_bound ha' hf)
    apply (sub_bound (sub_bound h₀ (mul_bound (mul_bound hb hf) hf')) hf₂).trans
    calc
      _ = (M ^ 3 + 2 * M ^ 2 + M) * m * E ^ 2 := by field_simp; ring
      _ ≤ _ := mul_le_mul_of_nonneg_right
        (mul_le_mul_of_nonneg_right (by linarith only [h1,h2,h3,h4]) hm.le) (sq_nonneg _)

end Asymptotics.TukeyLambdaRegular.Seam
