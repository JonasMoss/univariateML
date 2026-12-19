module

public import Mathlib.MeasureTheory.Integral.Bochner.Basic
public import Mathlib.Analysis.SpecialFunctions.Exp
public import Mathlib.Analysis.Real.Sqrt

set_option linter.style.header false

/-! # Truncated exponential tilts for a scan lower bound

A tilt centered at 1.30 times the root scale loses little mass when
restricted to the band from 1.25 to 1.35. Comparing with the two tilts
at the edges controls both tails using only exponential moments. The
upper edge also controls the diagonal in a second moment argument.

## Deviations

The moment comparison is an explicit hypothesis for a single variable.
No independence or joint moment assumptions are needed here.
-/

@[expose] public section
open Real MeasureTheory Set

namespace Asymptotics.GenBetaRidge
noncomputable section

def dose (r : ℝ) := 13/10 * sqrt r

def weight (r x : ℝ) := exp (dose r * x - (dose r)^2/2)

def clipped (r x : ℝ) :=
  if 5/4 * sqrt r ≤ x ∧ x ≤ 27/20 * sqrt r then weight r x else 0

theorem clipped_nonneg (r x : ℝ) : 0 ≤ clipped r x := by
  unfold clipped weight
  split <;> positivity

theorem clipped_le_weight (r x : ℝ) : clipped r x ≤ weight r x := by
  unfold clipped weight
  split
  · exact le_rfl
  exact (exp_pos _).le

theorem clipped_ne_zero {r x : ℝ} (h : clipped r x ≠ 0) :
    3*r/4 ≤ x^2/2 := by
  by_cases hr : 0 ≤ r
  · have hx : 5/4 * sqrt r ≤ x := by
      by_contra ht
      simp [clipped, ht] at h
    linarith [pow_le_pow_left₀ (by positivity) hx 2, sq_sqrt hr]
  linarith [sq_nonneg x]

theorem clipped_le_exp {r : ℝ} (hr : 0 ≤ r) (x : ℝ) :
    clipped r x ≤ exp (19/20*r) := by
  unfold clipped weight dose
  split
  · rename_i hx
    exact exp_le_exp.mpr (by
      linarith [mul_le_mul_of_nonneg_left hx.2 (sqrt_nonneg r), sq_sqrt hr])
  exact (exp_pos _).le

theorem measurable_clipped (r : ℝ) : Measurable (clipped r) := by
  exact Measurable.ite measurableSet_Icc (show Measurable (weight r) by unfold weight; fun_prop)
    measurable_const

private def tilt (w x : ℝ) := exp (w*x - w^2/2)

private theorem band_bound {r : ℝ} (hr : 0 ≤ r) (x : ℝ) :
    weight r x ≤ clipped r x + exp (-r/800) *
      (tilt (5/4 * sqrt r) x + tilt (27/20 * sqrt r) x) := by
  rw [clipped, mul_add]
  unfold tilt weight dose
  split
  · exact le_add_of_nonneg_right (by positivity)
  rename_i h
  rw [zero_add, ← exp_add, ← exp_add]
  push Not at h
  rcases le_or_gt (5/4 * sqrt r) x with hx | hx
  · refine le_add_of_nonneg_of_le (exp_pos _).le (exp_le_exp.mpr ?_)
    linarith [mul_le_mul_of_nonneg_left (h hx).le (sqrt_nonneg r), sq_sqrt hr]
  refine le_add_of_le_of_nonneg (exp_le_exp.mpr ?_) (exp_pos _).le
  linarith [mul_le_mul_of_nonneg_left hx.le (sqrt_nonneg r), sq_sqrt hr]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {X : Ω → ℝ}

private theorem tilt_integral {w ε : ℝ}
    (h : Integrable (fun ω ↦ exp (w * X ω)) P ∧
      exp (w ^ 2 / 2 - ε) ≤ (∫ ω, exp (w * X ω) ∂P) ∧
      (∫ ω, exp (w * X ω) ∂P) ≤ exp (w ^ 2 / 2 + ε)) :
    Integrable (fun ω ↦ tilt w (X ω)) P ∧
      exp (-ε) ≤ (∫ ω, tilt w (X ω) ∂P) ∧ (∫ ω, tilt w (X ω) ∂P) ≤ exp ε := by
  simp only [tilt, exp_sub, integral_div]
  refine ⟨h.1.div_const _, ?_, ?_⟩
  · rw [le_div_iff₀ (exp_pos _), ← exp_add, show -ε + w^2/2 = w^2/2 - ε by ring]
    exact h.2.1
  exact (div_le_div_of_nonneg_right h.2.2 (exp_pos _).le).trans_eq (by
    rw [exp_add, mul_div_cancel_left₀ _ (exp_pos _).ne'])

theorem clipped_lower {r ε : ℝ} (hr : 1 ≤ r) (_he : 0 ≤ ε) {X : Ω → ℝ}
    (h : ∀ w : ℝ, 0 ≤ w → w ≤ 2 * sqrt r →
      Integrable (fun ω ↦ exp (w * X ω)) P ∧
      exp (w^2/2 - ε) ≤ (∫ ω, exp (w * X ω) ∂P) ∧
      (∫ ω, exp (w * X ω) ∂P) ≤ exp (w^2/2 + ε))
    (hm : AEMeasurable X P) :
    Integrable (fun ω ↦ clipped r (X ω)) P ∧
      exp (-ε) - 2 * exp (ε - r/800) ≤ (∫ ω, clipped r (X ω) ∂P) ∧
      (∫ ω, clipped r (X ω) * clipped r (X ω) ∂P) ≤ exp (19/20*r + ε) := by
  have hr' := zero_le_one.trans hr
  have hs := sqrt_nonneg r
  have hw : Integrable (fun ω ↦ weight r (X ω)) P ∧
      exp (-ε) ≤ (∫ ω, weight r (X ω) ∂P) ∧ (∫ ω, weight r (X ω) ∂P) ≤ exp ε :=
    tilt_integral (h (dose r) (by unfold dose; positivity) (by unfold dose; linarith))
  have hc : Integrable (fun ω ↦ clipped r (X ω)) P := by
    refine hw.1.mono' ((measurable_clipped r).comp_aemeasurable hm).aestronglyMeasurable ?_
    exact ae_of_all _ fun ω ↦ by
      rw [Real.norm_eq_abs, abs_of_nonneg (clipped_nonneg _ _)]
      exact clipped_le_weight _ _
  refine ⟨hc, ?_, ?_⟩
  · obtain ⟨hl, _, hl'⟩ := tilt_integral (h (5/4 * sqrt r) (by positivity) (by linarith))
    obtain ⟨hu, _, hu'⟩ := tilt_integral (h (27/20 * sqrt r) (by positivity) (by linarith))
    have hi : Integrable (fun ω ↦ tilt (5/4 * sqrt r) (X ω) +
        tilt (27/20 * sqrt r) (X ω)) P := hl.add hu
    have ht := hw.2.1.trans (integral_mono hw.1 (hc.add (hi.const_mul (exp (-r/800))))
      (fun ω ↦ band_bound hr' (X ω)))
    simp only [Pi.add_apply] at ht
    rw [integral_add hc (hi.const_mul _), integral_const_mul, integral_add hl hu] at ht
    have he := mul_le_mul_of_nonneg_left (add_le_add hl' hu') (exp_pos (-r/800)).le
    rw [mul_add _ (exp ε) _, ← exp_add, show -r/800 + ε = ε - r/800 by ring] at he
    linarith
  calc
    _ ≤ ∫ ω, exp (19/20*r) * weight r (X ω) ∂P := by
      refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦
        mul_nonneg (clipped_nonneg _ _) (clipped_nonneg _ _)) (hw.1.const_mul _) ?_
      exact ae_of_all _ fun ω ↦ mul_le_mul (clipped_le_exp hr' _) (clipped_le_weight _ _)
        (clipped_nonneg _ _) (exp_pos _).le
    _ ≤ _ := by
      rw [integral_const_mul, exp_add]
      exact mul_le_mul_of_nonneg_left hw.2.2 (exp_pos _).le

end
end Asymptotics.GenBetaRidge
end
