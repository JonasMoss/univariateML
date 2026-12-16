module

public import Asymptotics.Families.EdgeShapePeak
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Normalization on both hard faces and the compactified shape chart

On each side, dilation by the width gives that side a share of the
total probability equal to its proportion of the total width. A side
of width zero contributes zero. The single join has Lebesgue measure zero.

## Deviations

The argument applies to valid trials with positive total width.
It allows either individual width to vanish and covers the reciprocal
shape zero limit.
-/

public section

open Set Filter MeasureTheory

namespace Asymptotics.ThinEdge.ShapeKernel

variable {K : ℝ → ℝ → ℝ} {m t d a b W : ℝ}

private noncomputable def side (K : ℝ → ℝ → ℝ) (t W a : ℝ) :=
  (Ioi (0 : ℝ)).indicator (fun y ↦ if a = 0 then 0 else shapePeak K t / W * K t (y / a))

private theorem side_mass (h : ShapeKernel K m) (ht : t ∈ Icc 0 m⁻¹)
    (hW : 0 < W) (ha : 0 ≤ a) :
    Integrable (side K t W a) ∧ (∫ y, side K t W a y) = a / W := by
  rcases ha.eq_or_lt with ha | ha
  · subst a
    simp [side]
  have he : (∫ y, side K t W a y) = a / W := by
    simp only [side, ite_eq_right ha.ne', integral_indicator measurableSet_Ioi,
      integral_const_mul]
    have hs := integral_comp_mul_right_Ioi (K t) 0 (inv_pos.mpr ha)
    simp only [zero_mul, inv_inv, smul_eq_mul] at hs
    simp_rw [div_eq_mul_inv]
    rw [hs, shapePeak]
    field_simp [(h.kernel_mass_pos ht).ne']
  exact ⟨Integrable.of_integral_ne_zero (he.trans_ne (div_pos ha hW).ne'), he⟩

private theorem split_density :
    (fun x ↦ shapeDensity K (x + d) (d, a, b, t)) =ᵐ[volume]
      (fun x ↦ side K t (a + b) b x + side K t (a + b) a (-x)) := by
  filter_upwards [volume.ae_ne (0 : ℝ)] with x hx
  have he : d - (x + d) = -x := by ring
  rcases hx.lt_or_gt with hx | hx
  · have hn := neg_pos.mpr hx
    rw [side, side, indicator_of_notMem (notMem_Ioi.mpr hx.le),
      indicator_of_mem (mem_Ioi.mpr hn)]
    simp [shapeDensity, he, hx, hx.not_gt, max_eq_right hx.le, max_eq_left hn.le]
  · have hn := neg_neg_of_pos hx
    rw [side, side, indicator_of_mem (mem_Ioi.mpr hx),
      indicator_of_notMem (notMem_Ioi.mpr hn.le)]
    simp [shapeDensity, he, hx, hx.not_gt, max_eq_left hx.le, max_eq_right hn.le]

theorem density_mass (h : ShapeKernel K m) {z : ShapeTrial} (hz : ValidShape m z) :
    Integrable (fun x ↦ shapeDensity K x z) ∧ (∫ x, shapeDensity K x z) = 1 := by
  obtain ⟨d, a, b, t⟩ := z
  obtain ⟨ha, hb, hw, ht⟩ := hz
  obtain ⟨hia, hea⟩ := h.side_mass ht hw ha
  obtain ⟨hib, heb⟩ := h.side_mass ht hw hb
  have hneg : MeasurePreserving (fun x : ℝ ↦ -x) volume volume :=
    ⟨measurable_neg, Measure.map_neg_eq_self volume⟩
  have hl : (∫ x, side K t (a + b) a (-x)) = a / (a + b) :=
    (hneg.integral_comp (Homeomorph.neg ℝ).measurableEmbedding _).trans hea
  have hs := (measurePreserving_add_right (volume : Measure ℝ) d).integral_comp
    (Homeomorph.addRight d).measurableEmbedding (fun x ↦ shapeDensity K x (d, a, b, t))
  have hi : Integrable (fun x ↦ side K t (a + b) a (-x)) :=
    hneg.integrable_comp_of_integrable hia
  have he : (∫ x, shapeDensity K x (d, a, b, t)) = 1 := by
    rw [← hs, integral_congr_ae split_density, integral_add hib hi, hl, heb,
      ← add_div, add_comm b, div_self hw.ne']
  exact ⟨Integrable.of_integral_ne_zero (he.trans_ne one_ne_zero), he⟩

end Asymptotics.ThinEdge.ShapeKernel
end
