module

public import Asymptotics.Basic.Model
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar

set_option linter.style.header false

/-!
# Normalizing a finite window of edge arrivals

Put the last arrival first in the product measure. At each nonzero value
of that arrival, the change to ratios is a nonzero scalar dilation of the
remaining coordinates and preserves null sets.

## Deviations

The transfer is for product Lebesgue measure. A sampling law may use the
result by establishing absolute continuity on the finite window.
-/

@[expose] public section

open MeasureTheory

namespace Asymptotics.ThinEdge

/-- The intermediate arrivals, the last arrival, and the first arrival. -/
abbrev Window (k : ℕ) := ((Fin k → ℝ) × ℝ) × ℝ

/-- Keep the last arrival and express all other arrivals in units of it. -/
noncomputable def ratios {k : ℕ} (z : Window k) : Window k :=
  ((fun i ↦ z.1.1 i / z.1.2, z.1.2), z.2 / z.1.2)

private theorem scale_window (k : ℕ) :
    QuasiMeasurePreserving
      (fun z : ℝ × ((Fin k → ℝ) × ℝ) ↦ (z.1, z.1⁻¹ • z.2)) volume volume := by
  let E := (Fin k → ℝ) × ℝ
  let F := fun z : ℝ × E ↦ (z.1, z.1⁻¹ • z.2)
  have hm : Measurable F := measurable_fst.prodMk (measurable_fst.inv.smul measurable_snd)
  refine ⟨hm.aemeasurable, Measure.AbsolutelyContinuous.mk fun A hA hzero ↦ ?_⟩
  rw [Measure.map_apply hm hA]
  change (volume : Measure ℝ).prod (volume : Measure E) A = 0 at hzero
  apply Measure.measure_prod_null_of_ae_null (hm hA)
  filter_upwards [Measure.measure_ae_null_of_prod_null hzero, volume.ae_ne (0 : ℝ)]
    with s hsec hs
  exact (Measure.quasiMeasurePreserving_smul
    ((volume : Measure (Fin k → ℝ)).prod (volume : Measure ℝ))
    (inv_ne_zero hs)).preimage_null hsec

theorem ae_ratios {k : ℕ} {P : Window k → Prop}
    (h : ∀ᵐ z ∂(volume : Measure (Window k)), P z) :
    ∀ᵐ z ∂(volume : Measure (Window k)), 0 < z.1.2 → P (ratios z) := by
  have hs : MeasurePreserving (fun z : Window k ↦ (z.1.2, z.1.1, z.2)) volume volume :=
    (measurePreserving_prodAssoc volume volume volume).comp
      (Measure.measurePreserving_swap.prod (MeasurePreserving.id volume))
  have ht : MeasurePreserving (fun z : ℝ × ((Fin k → ℝ) × ℝ) ↦ ((z.2.1, z.1), z.2.2))
      volume volume :=
    (Measure.measurePreserving_swap.prod (MeasurePreserving.id volume)).comp
      ((measurePreserving_prodAssoc volume volume volume).symm MeasurableEquiv.prodAssoc)
  have ha := hs.quasiMeasurePreserving.ae ((scale_window k).ae (ht.quasiMeasurePreserving.ae h))
  filter_upwards [ha] with z hz _
  simpa only [ratios, div_eq_inv_mul, Pi.smul_def, smul_eq_mul,
    Prod.smul_fst, Prod.smul_snd] using hz

end Asymptotics.ThinEdge

end
