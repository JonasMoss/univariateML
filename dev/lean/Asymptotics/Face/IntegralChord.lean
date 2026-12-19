module

public import Asymptotics.Face.SelectionChord

set_option linter.style.header false

/-! # Passing a log likelihood chord through an integral

Normalize each of the three kernels to integrate to one. The linear
defects in the elementary log bound then have integral zero.

## Deviations

The envelope is on the combined chord times the central normalized
kernel. The three log kernels need not be separately integrable.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.Face.ExactSelection
noncomputable section

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}

theorem normalized_loss {f g F G : ℝ} (hf : 0 < f) (hg : 0 < g)
    (hF : 0 < F) (hG : 0 < G) :
    f / F * (log F - log G) ≤
      f / F * (log f - log g) + (g / G - f / F) := by
  have hp := div_pos hf hF
  have hq := div_pos hg hG
  have h := log_le_sub_one_of_pos (div_pos hq hp)
  rw [log_div hq.ne' hp.ne', log_div hg.ne' hG.ne', log_div hf.ne' hF.ne'] at h
  have h' := mul_le_mul_of_nonneg_left h hp.le
  rw [mul_sub _ _ (1 : ℝ), mul_div_cancel₀ _ hp.ne', mul_one] at h'
  linarith

def Normalized (μ : Measure X) (f : X → ℝ) (F : ℝ) :=
  0 < F ∧ (∀ x, 0 < f x) ∧ Integrable (fun x ↦ f x / F) μ ∧
    (∫ x, f x / F ∂μ) = 1

theorem integral_chord {f g h B : X → ℝ} {F G H a b : ℝ}
    (hf : Normalized μ f F) (hg : Normalized μ g G) (hh : Normalized μ h H)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hi : Integrable B μ)
    (hc : ∀ᵐ x ∂μ, f x / F * (b * (log (f x) - log (g x)) +
      a * (log (f x) - log (h x))) ≤ B x) :
    b * (log F - log G) + a * (log F - log H) ≤ ∫ x, B x ∂μ := by
  let D := b * (log F - log G) + a * (log F - log H)
  have ht : (∫ x, f x / F * D ∂μ) ≤
      ∫ x, B x + b * (g x / G - f x / F) + a * (h x / H - f x / F) ∂μ := by
    refine integral_mono_ae (hf.2.2.1.mul_const D)
      ((hi.add ((hg.2.2.1.sub hf.2.2.1).const_mul b)).add
        ((hh.2.2.1.sub hf.2.2.1).const_mul a)) ?_
    filter_upwards [hc] with x hx
    have h₁ := normalized_loss (hf.2.1 x) (hg.2.1 x) hf.1 hg.1
    have h₂ := normalized_loss (hf.2.1 x) (hh.2.1 x) hf.1 hh.1
    unfold D
    linarith only [hx, mul_le_mul_of_nonneg_left h₁ hb, mul_le_mul_of_nonneg_left h₂ ha]
  erw [integral_mul_const, integral_add (hi.add ((hg.2.2.1.sub hf.2.2.1).const_mul b))
    ((hh.2.2.1.sub hf.2.2.1).const_mul a), integral_add hi ((hg.2.2.1.sub hf.2.2.1).const_mul b),
    integral_const_mul, integral_const_mul, integral_sub hg.2.2.1 hf.2.2.1,
    integral_sub hh.2.2.1 hf.2.2.1, hf.2.2.2, hg.2.2.2, hh.2.2.2] at ht
  simpa only [one_mul, sub_self, mul_zero, add_zero] using ht

end
end Asymptotics.Face.ExactSelection
end
