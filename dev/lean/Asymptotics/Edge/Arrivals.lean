module

public import Asymptotics.Endpoint.ArrivalSums
public import PaperLib.Probability.FunctionalLimit.PoissonLimit
import TauCeti.Probability.Distributions.Exponential.Basic
import TauCeti.Probability.StrongLaw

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

On the canonical space `stdExpSpace` of rate-one gaps, the points
`point j` are positive, grow linearly almost surely, and so carry
summable exponential weights at every scale.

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

/-! ### The rate-one Poisson process on `stdExpSpace` -/

theorem positive : ∀ᵐ x ∂stdExpSpace, ∀ j, 0 < x j := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  apply ae_all_iff.2
  intro j
  rw [stdExpSpace_def]
  exact TauCeti.Probability.ae_pos_of_hasLaw_expMeasure
    (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1) j).hasLaw

theorem mean : ∀ᵐ x ∂stdExpSpace,
    Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * ∑ i ∈ Finset.range n, x i) atTop (𝓝 1) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hi : Integrable (fun x : ℝ ↦ x) (expMeasure 1) := by
    simpa [id] using TauCeti.Probability.integrable_pow_expMeasure (r := 1) one_pos 1
  have H := TauCeti.Probability.strong_law_ae_infinitePi (expMeasure 1) hi
  rw [TauCeti.Probability.integral_id_expMeasure one_pos, inv_one] at H
  simpa only [stdExpSpace_def, id_eq, smul_eq_mul] using H

/-- The arrival times grow at least linearly. -/
theorem linear : ∀ᵐ x ∂stdExpSpace,
    ∀ᶠ k : ℕ in atTop, ((k : ℝ) + 1) / 2 ≤ OrderedArrivals.times x k := by
  filter_upwards [mean] with x hx
  filter_upwards [(hx.comp (tendsto_add_atTop_nat 1)).eventually
    (Ioi_mem_nhds (by norm_num : (1 / 2 : ℝ) < 1))] with k hk
  simp only [Function.comp_apply, Set.mem_Ioi, Nat.cast_add, Nat.cast_one] at hk
  rw [lt_inv_mul_iff₀ (by positivity)] at hk
  rw [OrderedArrivals.times]
  linarith

/-- Exponential weights of a sequence of linear growth are summable. -/
theorem summable_exp {R c : ℝ} (hR : 0 < R) (hc : 0 < c) {z : ℕ → ℝ}
    (hz : ∀ᶠ j : ℕ in atTop, c * j ≤ z j) : Summable fun j ↦ Real.exp (-z j / R) := by
  apply Summable.of_norm_bounded_eventually_nat (summable_geometric_of_lt_one
    (Real.exp_pos (-c / R)).le (Real.exp_lt_one_iff.mpr (div_neg_of_neg_of_pos (neg_neg_of_pos hc) hR)))
  filter_upwards [hz] with j hj
  rw [Real.norm_of_nonneg (Real.exp_pos _).le, ← Real.exp_nat_mul]
  apply Real.exp_le_exp.mpr
  have h := div_le_div_of_nonneg_right hj hR.le
  rw [mul_div_assoc] at h
  linarith [show (j : ℝ) * (-c / R) = -(c * (j / R)) by ring, neg_div R (z j)]

/-- The `j`-th point, counted from zero, of the renewal process with
rate-one exponential gaps. -/
noncomputable def point (j : ℕ) (x : ℕ → ℝ) : ℝ :=
  (TauCeti.Probability.arrival stdPoissonInterarrival (j + 1) x : ℝ)

theorem point_measurable (j : ℕ) : Measurable (point j) :=
  measurable_coe_nnreal_real.comp
    (TauCeti.Probability.measurable_arrival measurable_stdPoissonInterarrival (j + 1))

theorem point_pos (j : ℕ) (x : ℕ → ℝ) : 0 < point j x := by
  unfold point
  rw [TauCeti.Probability.arrival_succ, NNReal.coe_add]
  exact add_pos_of_nonneg_of_pos (NNReal.coe_nonneg _)
    (by exact_mod_cast stdPoissonInterarrival_pos j x)

theorem point_eq {x : ℕ → ℝ} (hx : ∀ i, 0 < x i) (j : ℕ) :
    point j x = OrderedArrivals.times x j := by
  simp [point, OrderedArrivals.times, TauCeti.Probability.arrival_def, stdPoissonInterarrival_def,
    hx, Real.coe_toNNReal _ (hx _).le]

theorem point_linear : ∀ᵐ x ∂stdExpSpace, ∀ᶠ j : ℕ in atTop, ((j : ℝ) + 1) / 2 ≤ point j x := by
  filter_upwards [positive, linear] with x hx hl
  simpa only [point_eq hx] using hl

theorem point_summable {R : ℝ} (hR : 0 < R) :
    ∀ᵐ x ∂stdExpSpace, Summable fun j ↦ Real.exp (-point j x / R) := by
  filter_upwards [point_linear] with x hx
  exact summable_exp hR (by norm_num : (0 : ℝ) < 1 / 2) (hx.mono fun j hj ↦ by linarith)

end Asymptotics.Arrivals
end
