module

public import Mathlib.MeasureTheory.Measure.WithDensity
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic

set_option linter.style.header false

/-!
# Interval mass under a bounded density

A law with density bounded by `C` against a restriction of Lebesgue
measure gives every interval of length `4d` mass at most `4dC`.

## Deviations

The density is real valued and nonnegative. The base measure is any
measure dominated by Lebesgue measure.
-/

public section

open Set MeasureTheory

namespace Asymptotics

theorem withDensity_interval_le {μ : Measure ℝ} (hμ : μ ≤ volume) {f : ℝ → ℝ} {C : ℝ}
    (hC : ∀ x, f x ≤ C) (h0 : ∀ x, 0 ≤ f x) (m d : ℝ) (hd : 0 < d) :
    ((μ.withDensity fun x ↦ ENNReal.ofReal (f x)) (Icc (m-2*d) (m+2*d))).toReal ≤ C*(4*d) := by
  have hC0 : 0 ≤ C := (h0 0).trans (hC 0)
  have hh : (μ.withDensity fun x ↦ ENNReal.ofReal (f x)) (Icc (m-2*d) (m+2*d)) ≤
      ENNReal.ofReal (C*(4*d)) := by
    rw [withDensity_apply _ measurableSet_Icc]
    calc
      _ ≤ ∫⁻ _ in Icc (m-2*d) (m+2*d), ENNReal.ofReal C ∂volume :=
        lintegral_mono' (Measure.restrict_mono subset_rfl hμ)
          fun x ↦ ENNReal.ofReal_le_ofReal (hC x)
      _ = _ := by
        rw [setLIntegral_const, Real.volume_Icc, ← ENNReal.ofReal_mul hC0]
        congr 1
        ring
  exact (ENNReal.toReal_mono ENNReal.ofReal_ne_top hh).trans_eq
    (ENNReal.toReal_ofReal (by positivity))

end Asymptotics

end
