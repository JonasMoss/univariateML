module

public import Mathlib.MeasureTheory.Integral.Bochner.Basic
public import Mathlib.Analysis.SpecialFunctions.Exp

set_option linter.style.header false

/-! # A quadratic remainder for exponential Jensen

A centered variable has mean positive part equal to half its absolute
first moment. A supporting line to the quadratic Taylor bound on the
positive half-line therefore gives a lower bound in terms of that moment.

## Deviations

The variable and its exponential are integrable. No second moment
assumption is needed.
-/

public section
open Real MeasureTheory

namespace Asymptotics.GenBetaRidge

private theorem exp_lower (x t : ℝ) :
    (1 - t^2 / 2) + x + (t/2) * (|x| + x) ≤ exp x := by
  rcases le_total 0 x with hx | hx
  · rw [abs_of_nonneg hx]
    linarith [quadratic_le_exp_of_nonneg hx, sq_nonneg (x - t)]
  rw [abs_of_nonpos hx]
  linarith [add_one_le_exp x, sq_nonneg t]

theorem exp_quadratic {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {f : Ω → ℝ} (hf : Integrable f P) (hm : (∫ y, f y ∂P) = 0)
    (he : Integrable (fun y ↦ exp (f y)) P) :
    1 + (∫ y, |f y| ∂P)^2 / 8 ≤ ∫ y, exp (f y) ∂P := by
  let t := (∫ y, |f y| ∂P) / 2
  have h : (∫ y, (1 - t^2 / 2) + f y + (t/2) * (|f y| + f y) ∂P) ≤ ∫ y, exp (f y) ∂P :=
    integral_mono (((integrable_const _).add hf).add ((hf.abs.add hf).const_mul _))
      he (fun y ↦ exp_lower (f y) t)
  have h₁ : Integrable (fun y ↦ (1 - t^2 / 2) + f y) P := (integrable_const _).add hf
  have h₂ : Integrable (fun y ↦ (t/2) * (|f y| + f y)) P := (hf.abs.add hf).const_mul _
  rw [integral_add h₁ h₂,
    integral_add (integrable_const _) hf, integral_const_mul, integral_add hf.abs hf,
    hm, integral_const] at h
  simp only [probReal_univ, one_smul, add_zero] at h
  unfold t at h
  linarith

end Asymptotics.GenBetaRidge
end
