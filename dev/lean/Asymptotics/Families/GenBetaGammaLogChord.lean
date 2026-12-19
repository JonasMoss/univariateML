module

public import Asymptotics.Singular.SkewNormalExpectation

set_option linter.style.header false

/-! # Weighted second differences of a log normalizer

Compare the two exponential integrals with a common central integral.
The tangent inequality for the logarithm bounds the weighted second
difference from above. Only the exponential requires a Taylor remainder.

## Deviations

A positive lower bound is required for the central integral. The two
step sizes can differ, with the backward step at most the forward one.
-/

public section
open MeasureTheory Real
namespace Asymptotics.GenBetaGamma

open Singular.SkewNormal (expQuotient expQuotient_bound expQuotient_identity)

private theorem exponential_step (x y : ℝ) :
    exp y - exp x ≤ (y - x) * exp x + (y - x)^2 * (exp x + exp y) := by
  have hq : expQuotient (y - x) ≤ 1 + exp (y - x) :=
    (le_abs_self _).trans ((expQuotient_bound _).trans (half_le_self (by positivity)))
  have he := mul_le_mul_of_nonneg_right hq (sq_nonneg (y - x))
  rw [expQuotient_identity] at he
  have h := mul_le_mul_of_nonneg_right he (exp_pos x).le
  rw [sub_mul, sub_mul, ← exp_add, sub_add_cancel, one_mul,
    mul_right_comm, add_mul, ← exp_add, sub_add_cancel, one_mul] at h
  linarith

private theorem exponential_chord {x y z a b e : ℝ} (ha : 0 < a) (hb : 0 < b)
    (hba : b ≤ a) (he : 0 ≤ e)
    (h₀ : |b * (y - x) + a * (z - x)| * exp x ≤ b * a ^ 2 * e)
    (h₁ : (y - x) ^ 2 * (exp x + exp y) ≤ a ^ 2 * e)
    (h₂ : (z - x) ^ 2 * (exp x + exp z) ≤ b ^ 2 * e) :
    b * (exp y - exp x) + a * (exp z - exp x) ≤ b * a^2 * 3 * e := by
  have hx := (mul_le_mul_of_nonneg_right (le_abs_self _) (exp_pos x).le).trans h₀
  have hy := mul_le_mul_of_nonneg_left ((exponential_step x y).trans
    (add_le_add le_rfl h₁)) hb.le
  have hz := mul_le_mul_of_nonneg_left ((exponential_step x z).trans
    (add_le_add le_rfl h₂)) ha.le
  have hs := mul_le_mul_of_nonneg_right hba (show 0 ≤ b * a * e by positivity)
  linarith

private theorem log_step {x y : ℝ} (hx : 0 < x) (hy : 0 < y) :
    log y - log x ≤ (y - x) / x := by
  rw [← log_div hy.ne' hx.ne', sub_div, div_self hx.ne']
  exact log_le_sub_one_of_pos (div_pos hy hx)

theorem log_chord {X : Type*} [MeasurableSpace X] {μ : Measure X} {A B C E : X → ℝ}
    {a b d : ℝ} (ha : 0 < a) (hb : 0 < b) (hba : b ≤ a) (hd : 0 < d)
    (hA : Integrable (fun x ↦ exp (A x)) μ) (hB : Integrable (fun x ↦ exp (B x)) μ)
    (hC : Integrable (fun x ↦ exp (C x)) μ) (hF : d ≤ ∫ x, exp (A x) ∂μ)
    (hG : 0 < ∫ x, exp (B x) ∂μ) (hH : 0 < ∫ x, exp (C x) ∂μ)
    (hi : Integrable E μ) (he : ∀ x, 0 ≤ E x)
    (h₀ : ∀ x, |b * (B x - A x) + a * (C x - A x)| * exp (A x) ≤ b * a ^ 2 * E x)
    (h₁ : ∀ x, (B x - A x) ^ 2 * (exp (A x) + exp (B x)) ≤ a ^ 2 * E x)
    (h₂ : ∀ x, (C x - A x) ^ 2 * (exp (A x) + exp (C x)) ≤ b ^ 2 * E x) :
    b * (log (∫ x, exp (B x) ∂μ) - log (∫ x, exp (A x) ∂μ)) +
      a * (log (∫ x, exp (C x) ∂μ) - log (∫ x, exp (A x) ∂μ)) ≤
      b * a^2 * (3 * (∫ x, E x ∂μ) / d) := by
  have hpos := hd.trans_le hF
  have hu : Integrable (fun x ↦ b * (exp (B x) - exp (A x))) μ :=
    (hB.sub hA).const_mul b
  have hv : Integrable (fun x ↦ a * (exp (C x) - exp (A x))) μ :=
    (hC.sub hA).const_mul a
  have hm : (∫ x, b * (exp (B x) - exp (A x)) + a * (exp (C x) - exp (A x)) ∂μ) ≤
      ∫ x, b * a^2 * 3 * E x ∂μ :=
    integral_mono (hu.add hv) (hi.const_mul _) fun x ↦
      exponential_chord ha hb hba (he x) (h₀ x) (h₁ x) (h₂ x)
  rw [integral_add hu hv, integral_const_mul, integral_const_mul, integral_const_mul,
    integral_sub hB hA, integral_sub hC hA] at hm
  refine (add_le_add (mul_le_mul_of_nonneg_left (log_step hpos hG) hb.le)
    (mul_le_mul_of_nonneg_left (log_step hpos hH) ha.le)).trans ?_
  rw [← mul_div_assoc, ← mul_div_assoc, ← add_div]
  refine (div_le_div_of_nonneg_right hm hpos.le).trans ?_
  rw [← mul_div_assoc, ← mul_assoc]
  exact div_le_div_of_nonneg_left
    (mul_nonneg (by positivity) (integral_nonneg he)) hd hF

end Asymptotics.GenBetaGamma
end
