module

public import Asymptotics.Confine.Basic
import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap
import Mathlib.MeasureTheory.Measure.WithDensity

set_option linter.style.header false

/-! # Excluding competitors that lose mass outside the true support

On the true support the expected likelihood ratio equals the mass a
competitor places there. The logarithm's tangent at one gives an
integrable upper bound even if the log ratio has no finite expectation.

## Deviations

The competing density is strictly positive. The truth has a real log
density on its support with an arbitrary measurable extension outside.
-/

public section
open Real Set MeasureTheory
namespace Asymptotics

theorem support_gap {X : Type*} [MeasurableSpace X] {μ ν : Measure X}
    [IsProbabilityMeasure ν] {S : Set X} (hS : MeasurableSet S) (hSc : 0 < μ Sᶜ)
    {L G : X → ℝ} (hL : Measurable L) (hG : Measurable G)
    (hν : ν = μ.withDensity (fun x ↦ ENNReal.ofReal (S.indicator (fun t ↦ exp (L t)) x)))
    (hLi : Integrable L ν) (hGi : Integrable (fun x ↦ exp (G x)) μ)
    (hGn : (∫ x, exp (G x) ∂μ) = 1) :
    ∃ g : X → ℝ, Measurable g ∧ Integrable g ν ∧ (∀ x, G x ≤ g x) ∧
      (∫ x, g x ∂ν) < ∫ x, L x ∂ν := by
  let r (x : X) := exp (G x - L x)
  let f (x : X) := ENNReal.ofReal (S.indicator (fun t ↦ exp (L t)) x)
  have hf : Measurable f := (hL.exp.indicator hS).ennreal_ofReal
  have he (x : X) : (f x).toReal • r x = S.indicator (fun t ↦ exp (G t)) x := by
    by_cases hx : x ∈ S
    · simp only [f, r, indicator_of_mem hx, ENNReal.toReal_ofReal (exp_pos _).le,
        smul_eq_mul, ← exp_add, add_sub_cancel]
    · simp [f, hx]
  have hi : Integrable r ν := by
    rw [hν, integrable_withDensity_iff_integrable_smul' hf
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [he]
    exact hGi.indicator hS
  have hm : (∫ x, r x ∂ν) < 1 := by
    rw [hν, integral_withDensity_eq_integral_toReal_smul hf
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp_rw [he]
    rw [integral_indicator hS]
    have hp : 0 < ∫ x in Sᶜ, exp (G x) ∂μ := by
      apply (setIntegral_pos_iff_support_of_nonneg_ae
        (ae_of_all _ fun x ↦ (exp_pos (G x)).le) hGi.integrableOn).mpr
      exact hSc.trans_le (measure_mono fun x hx ↦ ⟨(exp_pos _).ne', hx⟩)
    exact lt_of_lt_of_eq (lt_add_of_pos_right _ hp) ((integral_add_compl hS hGi).trans hGn)
  refine ⟨fun x ↦ L x + r x - 1, (hL.add (hG.sub hL).exp).sub_const _,
    (hLi.add hi).sub (integrable_const _), fun x ↦ ?_, ?_⟩
  · unfold r
    linarith [add_one_le_exp (G x - L x)]
  · rw [integral_sub (show Integrable (fun x ↦ L x + r x) ν from hLi.add hi) (integrable_const _),
      integral_add hLi hi,
      integral_const, probReal_univ, one_smul]
    linarith

end Asymptotics
