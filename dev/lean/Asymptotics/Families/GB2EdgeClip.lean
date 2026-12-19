module

public import Asymptotics.Families.LogConcavePopulation
public import Asymptotics.Families.LogConcavePeak
public import Mathlib.Probability.Distributions.Exponential

set_option linter.style.header false

/-! # Clipped likelihood for exponential data

Two separated tails of the exponential distribution keep the average
absolute deviation uniformly positive. The resulting peak bound permits
comparison of clipped likelihoods by the empirical CDF, even for trials
chosen after seeing each row.

## Deviations

This deterministic implication requires convergence of the empirical
CDF and an asymptotic benchmark for the mean log likelihood. The trials
are normalized log-concave densities on the full line.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GB2Edge
open TauCeti.Probability LogConcaveFit

private theorem empirical_avg {n : ℕ} [NeZero n] (y : Fin n → ℝ) {f : ℝ → ℝ}
    (hf : Measurable f) :
    (∫ z, f z ∂(empiricalMeasureOfFintype y : Measure ℝ)) = (∑ i, f (y i)) / n := by
  rw [integral_empiricalMeasureOfFintype hf.stronglyMeasurable, Fintype.card_fin,
    smul_eq_mul, div_eq_inv_mul]

private theorem deviation_tail {n : ℕ} [NeZero n] (y : Fin n → ℝ)
    {A : Set ℝ} (ha : MeasurableSet A) (m : ℝ) (h : ∀ z ∈ A, 1 ≤ |z - m|) :
    (empiricalMeasureOfFintype y : Measure ℝ).real A ≤ (∑ i, |y i-m|) / n := by
  rw [← integral_indicator_one ha,
    empirical_avg y ((show Measurable (1 : ℝ → ℝ) from measurable_const).indicator ha)]
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg _)
  apply Finset.sum_le_sum
  intro i _
  by_cases hi : y i ∈ A
  · rw [indicator_of_mem hi]
    exact h _ hi
  · rw [indicator_of_notMem hi]
    exact abs_nonneg _

private theorem exponential_spread :
    ∃ d > (0:ℝ), ∀ {n : ℕ} [NeZero n] (y : Fin n → ℝ),
      kolmogorovSmirnovDist (empiricalMeasureOfFintype y) (expMeasure 1) < d →
      ∀ m : ℝ, d ≤ (∑ i, |y i-m|) / n := by
  have hl : 0 < cdf (expMeasure 1) 1 := by
    rw [cdf_expMeasure_eq one_pos, ite_eq_left zero_le_one, sub_pos, exp_lt_one_iff]
    norm_num
  have hr : 0 < 1 - cdf (expMeasure 1) 3 := by
    rw [cdf_expMeasure_eq one_pos, ite_eq_left (by norm_num), sub_sub_cancel]
    exact exp_pos _
  let d := min (cdf (expMeasure 1) 1) (1 - cdf (expMeasure 1) 3) / 2
  refine ⟨d, half_pos (lt_min hl hr), ?_⟩
  intro n _ y hks m
  let μ : Measure ℝ := empiricalMeasureOfFintype y
  rcases le_total 2 m with hm|hm
  · have hh := (abs_lt.mp ((abs_cdf_sub_le_kolmogorovSmirnovDist μ _ 1).trans_lt hks)).1
    have hd : 2*d ≤ cdf (expMeasure 1) 1 := by
      unfold d
      linarith [min_le_left (cdf (expMeasure 1) 1) (1 - cdf (expMeasure 1) 3)]
    refine le_trans ?_ (deviation_tail y measurableSet_Iic m (A := Iic 1) fun x hx ↦ ?_)
    · rw [← cdf_eq_real]
      change d ≤ cdf μ 1
      linarith
    · exact le_trans (by linarith [mem_Iic.mp hx] : 1 ≤ -(x-m)) (neg_le_abs _)
  · have hh := (abs_lt.mp ((abs_cdf_sub_le_kolmogorovSmirnovDist μ _ 3).trans_lt hks)).2
    have hd : 2*d ≤ 1 - cdf (expMeasure 1) 3 := by
      unfold d
      linarith [min_le_right (cdf (expMeasure 1) 1) (1 - cdf (expMeasure 1) 3)]
    refine le_trans ?_ (deviation_tail y measurableSet_Ioi m (A := Ioi 3) fun x hx ↦ ?_)
    · rw [← compl_Iic, probReal_compl_eq_one_sub measurableSet_Iic, ← cdf_eq_real]
      change d ≤ 1 - cdf μ 3
      linarith
    · exact le_trans (by linarith [mem_Ioi.mp hx] : 1 ≤ x-m) (le_abs_self _)

private theorem clip_avg {n : ℕ} [NeZero n] (y : Fin n → ℝ) {g : ℝ → ℝ}
    (hg : Measurable g) (K : ℝ) :
    (∑ i, g (y i)) / n + K ≤
      ∫ z, max (g z + K) 0 ∂(empiricalMeasureOfFintype y : Measure ℝ) := by
  rw [empirical_avg y ((hg.add_const K).max measurable_const)]
  have h : (∑ i, (g (y i) + K)) ≤ ∑ i, max (g (y i) + K) 0 :=
    Finset.sum_le_sum fun _ _ ↦ le_max_left _ _
  rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul] at h
  have hh := div_le_div_of_nonneg_right h (Nat.cast_nonneg n)
  rwa [add_div, mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr (NeZero.ne n))] at hh

/-- Every sequence of competing fits attains the clipped population benchmark
up to an arbitrarily small eventual error. -/
theorem sample_clip {N : ℕ → ℕ} [∀ n, NeZero (N n)] {y : (n : ℕ) → Fin (N n) → ℝ}
    {g : ℕ → ℝ → ℝ}
    (hks : Tendsto (fun n ↦ kolmogorovSmirnovDist (empiricalMeasureOfFintype (y n))
      (expMeasure 1)) atTop (𝓝 0))
    (hg : ∀ᶠ n in atTop, Density univ (g n))
    (hL : ∀ ε : ℝ, 0 < ε → ∀ᶠ n in atTop, -1 - ε ≤ (∑ i, g n (y n i)) / N n) :
    ∀ K : ℝ, 0 < K → ∀ η : ℝ, 0 < η →
      ∀ᶠ n in atTop, -1 + K - η < ∫ z, max (g n z + K) 0 ∂(expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let _ : NullSingletonClass (expMeasure 1) := by unfold expMeasure gammaMeasure; infer_instance
  obtain ⟨d,hd,hdev⟩ := exponential_spread
  obtain ⟨B,hB,hpeak⟩ := uniform_peak (c := -1 - 1) hd
  intro K hK η hη
  have he := (hks.const_mul 2).const_mul (B+K)
  rw [mul_zero, mul_zero] at he
  filter_upwards [hg, hks.eventually (Iio_mem_nhds hd),
    hL 1 one_pos, hL _ (half_pos hη), he.eventually (Iio_mem_nhds (half_pos hη))]
    with n H hks' hL' hall herr
  let μ : Measure ℝ := empiricalMeasureOfFintype (y n)
  have hp := hpeak (y n) (NeZero.pos _) univ (g n) (fun _ ↦ mem_univ _)
    H.concave H.integrable H.mass (hdev (y n) hks') hL'
  have hc := clipped_upper μ (expMeasure 1) H.support H.meas H.concave H.integrable hB hK hp
  simp only [indicator_univ] at hc
  have hm := clip_avg (y n) H.meas K
  change (B + K) * (2 * kolmogorovSmirnovDist μ (expMeasure 1)) < η / 2 at herr
  linarith only [hm, hc, hall, herr]

end Asymptotics.GB2Edge
end
