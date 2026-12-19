module

public import Asymptotics.Families.GenBetaSoftRecover
import all Asymptotics.Families.GenBetaFixedSlope
import all Asymptotics.Families.GenBetaSoftRecover

set_option linter.style.header false

/-! # Identifying the product rate on the generalized beta ridge

The exponential density has constant log slope. At any positive trial
triple the nonconstant part of the log slope drops by at least a factor
of two when its argument doubles. Comparing slopes therefore recovers
the product of lower shape and power, even for unbounded sequences.

## Deviations

The observational coordinate is the log distance to the fixed endpoint.
Only the product rate is asserted to converge. There is no restriction
on the positive sequence of trial powers.
-/

public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge

open GenBetaPowerLocal (V positiveDomain)
open GenBetaSuperunitShape (physicalLog)
open GenBetaFixed (slopeValue monotone_slope monotone_derivative_ae)
open GenBetaSoft (remainder slope_compare physical_deriv)

variable {v : ℕ → V}

/-- Two slopes identify the product rate for every exponential truth. -/
theorem recover_rate {r : ℝ} (hr : 0 < r) (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ physicalLog (v n) x) atTop
      (𝓝 (log r - r * x))) :
    Tendsto (fun n ↦ v n 0 * v n 1) atTop (𝓝 r) := by
  have hd : ∀ᵐ x : ℝ ∂volume, 0 < x →
      Tendsto (fun n ↦ slopeValue (v n) x) atTop (𝓝 (-r)) := by
    refine monotone_derivative_ae (f := fun n ↦ physicalLog (v n))
      (d := fun n ↦ slopeValue (v n)) (g := fun x ↦ log r - r*x) (r := fun _ ↦ -r)
      (fun n _ hx ↦ physical_deriv (hv n) hx) ?_ (fun n ↦ monotone_slope (hv n)) h
    intro x _
    simpa using ((hasDerivAt_id' x).const_mul r).const_sub (log r)
  obtain ⟨y, hy, hdy⟩ := Measure.exists_mem_of_measure_ne_zero_of_ae
    (isOpen_Ioo.measure_pos volume (nonempty_Ioo.mpr hr)).ne' (ae_restrict_of_ae hd)
  obtain ⟨z, hz, hdz⟩ := Measure.exists_mem_of_measure_ne_zero_of_ae
    (isOpen_Ioi.measure_pos volume (show (Ioi (y + y)).Nonempty from nonempty_Ioi)).ne'
    (ae_restrict_of_ae hd)
  have hs := hdy hy.1
  have hz' : y + y < z := hz
  have hdif := hs.sub (hdz ((add_pos hy.1 hy.1).trans hz'))
  rw [sub_self] at hdif
  have hrem : Tendsto (fun n ↦ remainder (v n) y) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_abs_tendsto_zero]
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ?_
      (fun _ ↦ abs_nonneg _) (fun n ↦ slope_compare (hv n) hy.1 hz'.le)
    simpa using hdif.abs.const_mul 2
  have ht := hrem.sub hs
  rw [sub_neg_eq_add, zero_add] at ht
  apply ht.congr'
  filter_upwards with n
  change remainder (v n) y - (-(v n 0 * v n 1) + remainder (v n) y) = v n 0 * v n 1
  ring

theorem recover_ae (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ᵐ x : ℝ ∂volume, 0 < x → Tendsto (fun n ↦ physicalLog (v n) x) atTop (𝓝 (-x))) :
    Tendsto (fun n ↦ v n 0 * v n 1) atTop (𝓝 1) :=
  recover_rate one_pos hv (by simpa only [log_one, one_mul, zero_sub] using h)

end Asymptotics.GenBetaRidge
end
