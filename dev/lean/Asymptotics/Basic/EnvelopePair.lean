module

public import Asymptotics.Basic.EnvelopeSlope
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false

/-!
# Coincident supporting slopes along two coordinates

Permuting the last two coordinates gives a common full measure set for both
one-dimensional envelope statements.

## Deviations

The reference law is a product. Only the two real coordinates need atomless
marginals.
-/

public section

open MeasureTheory

namespace Asymptotics.Envelope

private theorem swap_last_two {X Y Z : Type*} [MeasurableSpace X] [MeasurableSpace Y]
    [MeasurableSpace Z] (μ : Measure X) (ν : Measure Y) (ρ : Measure Z)
    [SFinite μ] [SFinite ν] [SFinite ρ] :
    MeasurePreserving (fun z : (X × Y) × Z ↦ ((z.1.1, z.2), z.1.2))
      ((μ.prod ν).prod ρ) ((μ.prod ρ).prod ν) := by
  have hs : MeasurePreserving Prod.swap (ν.prod ρ) (ρ.prod ν) :=
    Measure.measurePreserving_swap
  exact ((measurePreserving_prodAssoc μ ρ ν).symm MeasurableEquiv.prodAssoc).comp
    (((MeasurePreserving.id μ).prod hs).comp (measurePreserving_prodAssoc μ ν ρ))

theorem ae_pair {X : Type*} [TopologicalSpace X] [MeasurableSpace X]
    [BorelSpace X] [SecondCountableTopology X] (μ : Measure X) (ν ρ : Measure ℝ)
    [SFinite μ] [SFinite ν] [SFinite ρ] [NullSingletonClass ν] [NullSingletonClass ρ]
    {f : (X × ℝ) × ℝ → ℝ} (hf : LowerSemicontinuous f) :
    ∀ᵐ z ∂(μ.prod ν).prod ρ, SameSlope (fun t ↦ f ((z.1.1, t), z.2)) z.1.2 ∧
      SameSlope (fun t ↦ f (z.1, t)) z.2 := by
  let σ := fun z : (X × ℝ) × ℝ ↦ ((z.1.1, z.2), z.1.2)
  have hs : Continuous σ :=
    (continuous_fst.fst.prodMk continuous_snd).prodMk continuous_fst.snd
  have h₁ := ae_sameSlope (μ.prod ρ) ν (hf.comp hs)
  have h₂ := ae_sameSlope (μ.prod ν) ρ hf
  exact ((swap_last_two μ ν ρ).quasiMeasurePreserving.ae h₁).and h₂

end Asymptotics.Envelope

end
