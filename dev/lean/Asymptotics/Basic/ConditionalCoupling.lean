module

public import Mathlib.Probability.Kernel.CondDistrib
public import Mathlib.Probability.Kernel.Representation

set_option linter.style.header false

/-! # Transporting a joint law to a new realization of its first coordinate

A regular conditional distribution and an independent uniform draw suffice
to transport the second coordinate. This allows an arbitrary measurable
optimizer to accompany a statistic such as the ordered sample, even if the
optimizer itself depends on the original order.

## Deviations

The transported second coordinate takes values in a nonempty standard
Borel space. The coupling preserves the joint law and need not reproduce
the original second coordinate pathwise.
-/

public section

open MeasureTheory ProbabilityTheory

namespace Asymptotics.ConditionalCoupling

theorem couple {Ω Ω' E F : Type*}
    [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace E] [MeasurableSpace F]
    [StandardBorelSpace F] [Nonempty F]
    {P : Measure Ω} {Q : Measure Ω'} [IsFiniteMeasure P] [IsFiniteMeasure Q]
    {X : Ω → E} {Y : Ω' → E} {Z : Ω → F}
    (hX : AEMeasurable X P) (hZ : AEMeasurable Z P) (hY : Measurable Y) (he : P.map X = Q.map Y) :
    ∃ W : Ω' × unitInterval → F, Measurable W ∧
      (Q.prod volume).map (fun z ↦ (Y z.1, W z)) = P.map (fun w ↦ (X w, Z w)) := by
  obtain ⟨f, hf, hfK⟩ := (condDistrib Z X P).exists_measurable_map_eq_unitInterval
  let W (z : Ω' × unitInterval) := f (Y z.1) z.2
  have hW : Measurable W := hf.comp ((hY.comp measurable_fst).prodMk measurable_snd)
  refine ⟨W, hW, ?_⟩
  rw [← compProd_map_condDistrib hX hZ, he]
  ext s hs
  have h : Measurable (fun z ↦ (Y z.1, W z)) := (hY.comp measurable_fst).prodMk hW
  rw [Measure.map_apply h hs, Measure.prod_apply (h hs), Measure.compProd_apply hs,
    lintegral_map (Kernel.measurable_kernel_prodMk_left hs) hY]
  refine lintegral_congr fun w ↦ ?_
  rw [← hfK (Y w), Measure.map_apply hf.of_uncurry_left (measurable_prodMk_left hs)]
  rfl

end Asymptotics.ConditionalCoupling
