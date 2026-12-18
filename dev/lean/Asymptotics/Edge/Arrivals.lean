module

public import Asymptotics.Endpoint.ArrivalSums
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-!
# Poisson arrivals from exponential spacings

The canonical arrival objects behind every edge race. A row of `n`
independent rate-`r` exponential clocks, sorted, has the law of the
cumulative harmonic spacings `∑_{j ≤ k} E_j / ((n - j) r)` of rate-one
exponentials (Rényi). Scaled by `n`, these spacings are the coupled
arrivals `OrderedArrivals.coupled`, which converge on every path to the
arrival times `OrderedArrivals.times` of a rate-one Poisson process.

The law statement here is for every measurable permutation-invariant
statistic, as an equality of lower integrals. It is the exponential race:
the first clock rings at rate `n r` and the survivors restart.

## Deviations

None. The pathwise limits and all-rank sums are in
`Endpoint/OrderedArrivals` and `Endpoint/ArrivalSums`.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Arrivals

theorem expSpacingVector_measurable (n : ℕ) : Measurable (expSpacingVector n) :=
  Measurable.of_eval fun k ↦ by
    simp only [expSpacingVector_apply]
    exact Finset.measurable_sum _ fun j _ ↦ (measurable_pi_apply j).div_const _

/-- Scaling every clock by `1 / r` turns rate-one clocks into rate-`r` clocks. -/
theorem pi_map_div {n : ℕ} {r : ℝ} (hr : 0 < r) :
    (Measure.pi fun _ : Fin n ↦ expMeasure 1).map (fun x i ↦ x i / r) =
      Measure.pi fun _ : Fin n ↦ expMeasure r := by
  let := isProbabilityMeasure_expMeasure (r := 1) one_pos
  rw [Measure.pi_map_pi (f := fun _ x ↦ x / r) (fun _ ↦ by fun_prop)]
  congr 1
  funext
  convert TauCeti.Probability.expMeasure_map_const_mul (r := 1) (one_div_pos.mpr hr) using 2
  · funext x; ring
  · field_simp

/-- **Exponential race.** For a symmetric statistic, iid rate-`r` clocks
have the law of the cumulative harmonic spacings of rate-one clocks,
divided by `r`. -/
theorem race_lintegral (n : ℕ) {r : ℝ} (hr : 0 < r)
    (F : (Fin n → ℝ) → ℝ≥0∞) (hF : Measurable F)
    (hsym : ∀ (e : Equiv.Perm (Fin n)) x, F (x ∘ e) = F x) :
    (∫⁻ x, F (fun k ↦ expSpacingVector n x k / r) ∂Measure.pi fun _ ↦ expMeasure 1) =
      ∫⁻ x, F x ∂Measure.pi fun _ ↦ expMeasure r := by
  have hs := expSpacingVector_measurable n
  have hdiv : Measurable (fun (x : Fin n → ℝ) i ↦ x i / r) := by fun_prop
  have hsort : Measurable (fun (x : Fin n → ℝ) k ↦ TauCeti.orderStatistic k x) := by fun_prop
  have he (x : Fin n → ℝ) : (fun k ↦ expSpacingVector n x k / r) =
      expSpacingVector n (fun i ↦ x i / r) := by
    funext k
    simp only [expSpacingVector_apply, Finset.sum_div, div_div, mul_comm r]
  simp_rw [he]
  calc _ = ∫⁻ y, F (expSpacingVector n y) ∂(Measure.pi fun _ : Fin n ↦ expMeasure 1).map
        (fun x i ↦ x i / r) := (lintegral_map (hF.comp hs) hdiv).symm
    _ = ∫⁻ y, F y ∂(Measure.pi fun _ : Fin n ↦ expMeasure r).map (expSpacingVector n) := by
      rw [pi_map_div hr, lintegral_map hF hs]
    _ = ∫⁻ y, F (fun k ↦ TauCeti.orderStatistic k y) ∂Measure.pi fun _ ↦ expMeasure r := by
      rw [← map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector, lintegral_map hF hsort]
    _ = _ := lintegral_congr fun x ↦ by
      rw [show (fun k ↦ TauCeti.orderStatistic k x) = x ∘ Tuple.sort x from
        funext fun k ↦ TauCeti.orderStatistic_def k x, hsym]

/-- Scaled by the sample size, the rate-`1 / n` spacings are the coupled
arrivals of `OrderedArrivals`. -/
theorem expSpacing_eq_coupled {n k : ℕ} (hk : k < n) (x : ℕ → ℝ) :
    expSpacingVector n (fun i ↦ x i) ⟨k, hk⟩ / (1 / (n : ℝ)) = OrderedArrivals.coupled x n k := by
  rw [OrderedArrivals.coupled_eq hk, one_div, div_inv_eq_mul, mul_comm]

end Asymptotics.Arrivals
end
