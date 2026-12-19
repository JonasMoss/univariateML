module

public import Asymptotics.Families.GenBetaRidgeCenteredIncrement
public import Asymptotics.Families.GenBetaRidgeMoments
import Asymptotics.Families.GenBetaRidgePair

set_option linter.style.header false

/-! # Decay of cross moments along the power ridge

When two powers differ by at least a factor of L⁴, the product of their
square-root normalized kernels has expectation at most a constant over L.
The proof combines the first and second moments at the larger power with
the fourth moment at the smaller power.

## Deviations

This is an upper bound on the raw cross moment under the standard
exponential law.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge

private theorem cross_le {a b L x y : ℝ} (ha : 0 < a) (hb : 0 < b) (hab : L ^ 4 * a ≤ b)
    (hy : y ≤ 0) :
    L * √a * √b * (x*y) ≤ b * -y + a * x^4 + b * y^2 := by
  have hs : L^2 * √a ≤ √b := by
    apply le_of_sq_le_sq _ (sqrt_nonneg _)
    rw [mul_pow, sq_sqrt ha.le, sq_sqrt hb.le, ← pow_mul]
    exact hab
  have hx : -L*x ≤ L^2 + x^2 := by nlinarith [sq_nonneg (L+x)]
  have h₁ := mul_le_mul_of_nonneg_right hx
    (mul_nonneg (mul_nonneg (sqrt_nonneg a) (sqrt_nonneg b)) (neg_nonneg.mpr hy))
  have h₂ := mul_le_mul_of_nonneg_right hs (mul_nonneg (sqrt_nonneg b) (neg_nonneg.mpr hy))
  have h₃ : √a * x^2 * (√b * -y) ≤ a * x^4 + b * y^2 := by
    have h := sq_nonneg (√a * x^2 - √b * -y)
    rw [sub_sq, mul_pow, sq_sqrt ha.le, mul_pow, sq_sqrt hb.le] at h
    nlinarith [mul_nonneg ha.le (show 0 ≤ x^4 by positivity), mul_nonneg hb.le (sq_nonneg y)]
  linarith only [h₁, h₂, h₃, congrArg (fun z ↦ z * -y) (sq_sqrt hb.le)]

theorem kernel_cross :
    ∃ C > (0 : ℝ), ∀ {a b L : ℝ}, 0 < a → 1 ≤ L → L^4 * a ≤ b →
      (∫ y, kernel (a*y) * kernel (b*y) ∂expMeasure 1) ≤ C / (L * √a * √b) := by
  let B := ∫ x in Ioi (0:ℝ), kernel x ^ 4
  have hB : 0 ≤ B := integral_nonneg fun _ ↦ by positivity
  have hp : 0 ≤ deriv psi 1 := by
    simpa using (center_bounds one_pos).1.trans (center_bounds one_pos).2
  have hi := info_pos
  refine ⟨deriv psi 1 + B + info, by positivity, ?_⟩
  intro a b L ha hL hab
  have hL' := one_pos.trans_le hL
  have hb := lt_of_lt_of_le (by positivity) hab
  let _ := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  have hbm := memLp_of_mem_interior_integrableExpSet (kernel_exp_interior hb) 2
  have hb₁ : Integrable (fun y ↦ b * -kernel (b*y)) (expMeasure 1) :=
    (hbm.integrable (by norm_num)).neg.const_mul b
  have hb₂ := hbm.integrable_sq.const_mul b
  have ha₄ :=
    (integrable_pow_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 4).const_mul a
  rw [le_div_iff₀ (by positivity), mul_comm, ← integral_const_mul]
  calc
    _ ≤ ∫ y, b * -kernel (b*y) + a * kernel (a*y)^4 + b * kernel (b*y)^2 ∂expMeasure 1 := by
      refine integral_mono_ae ((pair_kernel_integrable ha hb).const_mul _)
        ((hb₁.add ha₄).add hb₂) ?_
      filter_upwards [ae_pos_expMeasure 1] with y hy
      exact cross_le ha hb hab (log_nonpos (sub_nonneg.mpr
        (exp_le_one_iff.mpr (neg_nonpos.mpr (mul_pos hb hy).le))) (sub_le_self _ (exp_pos _).le))
    _ ≤ _ := by
      rw [integral_add (f := fun y ↦ b * -kernel (b*y) + a * kernel (a*y)^4)
        (hb₁.add ha₄) hb₂, integral_add hb₁ ha₄, integral_const_mul,
        integral_neg, kernel_mean hb, neg_neg, integral_const_mul, integral_const_mul]
      exact add_le_add (add_le_add ((le_div_iff₀' hb).mp (center_bounds hb).2)
        ((le_div_iff₀' ha).mp (kernel_raw_fourth ha))) ((le_div_iff₀' hb).mp (kernel_raw_second hb))

end Asymptotics.GenBetaRidge
end
