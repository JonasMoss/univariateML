module

public import Asymptotics.Families.StudentConditionalTail
public import Asymptotics.Face.IntegralChord

import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Moving Student CDF chords

Translate all three truncation domains to the central half-line.
Only the central shape needs a high-order tail bound.

## Deviations

The three shifts are arbitrary. A weighted chord for the translated
log kernels is the input.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.StudentConditionalTail
noncomputable section

open SkewStudentNormalCDF Twopiece3StudentMills Face.ExactSelection

theorem normalized_shift {s : ℝ} (hs : s ∈ Icc (0 : ℝ) 1) (z w : ℝ) :
    Normalized (volume.restrict (Iic z)) (fun y ↦ kernelExt s (y + (w - z)))
      (ordinaryCDFExt s w) := by
  have hp := (mills_linear hs w).1
  refine ⟨hp, fun _ ↦ exp_pos _,
    ((kernel_integrable hs).comp_add_right (w - z)).integrableOn.div_const _,
    ?_⟩
  rw [integral_div, div_eq_iff hp.ne', one_mul, cdf_integral hs,
    ← integral_indicator measurableSet_Iic, ← integral_indicator measurableSet_Iic,
    ← integral_add_right_eq_self (μ := volume) ((Iic w).indicator (kernelExt s)) (w - z)]
  apply integral_congr_ae
  filter_upwards [] with y
  simp only [indicator, mem_Iic, show y + (w - z) ≤ w ↔ y ≤ z by
    constructor <;> intro h <;> linarith]

def mass := ∫ y : ℝ, (1 + y ^ 2)⁻¹

theorem mass_nonneg : 0 ≤ mass := integral_nonneg fun _ ↦ by positivity

theorem cdf_chord {a b C s r t z v w : ℝ} {k : ℕ}
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hC : 0 ≤ C) (hs : s ∈ Icc (0 : ℝ) 1)
    (hr : r ∈ Icc (0 : ℝ) 1) (ht : t ∈ Icc (0 : ℝ) 1)
    (hs' : s ≤ 1 / (2 * ((k + 1 : ℕ) : ℝ)))
    (h : ∀ y : ℝ, b * (log (kernelExt s y) - log (kernelExt r (y + (v - z)))) +
        a * (log (kernelExt s y) - log (kernelExt t (y + (w - z)))) ≤
      b * a ^ 2 * C * (1 + y ^ 2) ^ k) :
    b * (log (ordinaryCDFExt s z) - log (ordinaryCDFExt r v)) +
      a * (log (ordinaryCDFExt s z) - log (ordinaryCDFExt t w)) ≤
        b * a ^ 2 * (C * factor k z * mass) := by
  have hf : Normalized (volume.restrict (Iic z)) (kernelExt s) (ordinaryCDFExt s z) := by
    simpa using normalized_shift hs z z
  let D := b * a ^ 2 * C * factor k z
  have hd : 0 ≤ D := by unfold D factor; positivity
  have hi := integrable_inv_one_add_sq.const_mul D
  refine (integral_chord hf (normalized_shift hr z v) (normalized_shift ht z w)
    ha hb (hi.integrableOn (s := Iic z)) ?_).trans ?_
  swap
  · refine (setIntegral_mono_set (hi.integrableOn (s := univ))
      (ae_of_all _ fun _ ↦ by positivity) (ae_of_all _ fun _ _ ↦ mem_univ _)).trans_eq ?_
    rw [setIntegral_univ, integral_const_mul]
    unfold D mass
    ring
  filter_upwards [ae_restrict_mem measurableSet_Iic] with y hy
  have hp : 0 < kernelExt s y := exp_pos _
  refine (mul_le_mul_of_nonneg_left (h y) (div_pos hp hf.1).le).trans ?_
  have hl := mul_le_mul_of_nonneg_left (relative_tail k hs hs' hy)
    (show 0 ≤ b * a ^ 2 * C by positivity)
  unfold D
  linarith only [hl]

end
end Asymptotics.StudentConditionalTail
end
