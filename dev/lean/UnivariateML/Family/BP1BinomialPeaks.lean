module

public import UnivariateML.Family.MC2Binomial

import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.IntervalCases
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# Two strict local maxima of the all-free binomial size profile

The samples have one zero and either 177 or 178 copies of 100. The
profile is `BinomialSize.profile`, including the sample factorial terms.
-/

@[expose] public section

open scoped BigOperators
open Filter Finset Real Set

namespace UnivariateML.BP1BinomialPeaks

open BinomialSize

/-- One zero followed by `k` observations equal to 100. -/
def sample (k : ℕ) : Fin (k + 1) → ℕ := Fin.cases 0 (fun _ ↦ 100)

private theorem sum_sample {R : Type*} [AddCommMonoid R] (k : ℕ) (f : ℕ → R) :
    (∑ i, f (sample k i)) = f 0 + k • f 100 := by
  rw [Fin.sum_univ_succ]
  simp [sample]

private theorem mean_sample (k : ℕ) :
    mean (sample k) = (100 * (k : ℝ)) / (k + 1) := by
  unfold mean
  rw [sum_sample k (fun j ↦ (j : ℝ))]
  simp [nsmul_eq_mul, Nat.cast_add, mul_comm]

private theorem variance_sample (k : ℕ) :
    variance (sample k) = mean (sample k) * (100 / ((k : ℝ) + 1)) := by
  unfold variance
  rw [sum_sample k (fun j ↦ ((j : ℝ) - mean (sample k)) ^ 2)]
  simp only [Nat.cast_zero, Nat.cast_ofNat, nsmul_eq_mul,
    Nat.cast_add, Nat.cast_one, mean_sample]
  have hk : (k : ℝ) + 1 ≠ 0 := by positivity
  field_simp
  ring

private theorem feasible_sample {k N : ℕ} (hk : 0 < k) :
    N ∈ feasible (sample k) ↔ 100 ≤ N := by
  constructor
  · intro h
    exact h (Fin.succ ⟨0, hk⟩)
  · intro h i
    exact Fin.cases (Nat.zero_le N) (fun _ ↦ h) i

private theorem mean_pos {k : ℕ} (hk : 0 < k) : 0 < mean (sample k) := by
  rw [mean_sample]
  positivity

private theorem mean_lt_100 (k : ℕ) : mean (sample k) < 100 := by
  rw [mean_sample, div_lt_iff₀ (by positivity)]
  linarith

private def trials (k N : ℕ) : ℕ := (k + 1) * N
private def failures (k N : ℕ) : ℕ := trials k N - 100 * k

/-- The numerator after canceling the common success factor. `fast_choose`
divides out the observation factorial before exponentiation. -/
private def numerator (k N : ℕ) : ℕ :=
  (Nat.fast_choose N 100) ^ k * failures k N ^ failures k N

private def denominator (k N : ℕ) : ℕ := trials k N ^ trials k N

private theorem trials_pos {k N : ℕ} (hN : 100 ≤ N) : 0 < trials k N := by
  unfold trials
  exact Nat.mul_pos (Nat.succ_pos _) (by omega)

private theorem failures_pos {k N : ℕ} (hN : 100 ≤ N) : 0 < failures k N := by
  have h := Nat.mul_le_mul_left k hN
  rw [Nat.mul_comm k 100] at h
  unfold failures trials
  rw [Nat.add_mul, Nat.one_mul]
  omega

private theorem cast_failures {k N : ℕ} (hN : 100 ≤ N) :
    (failures k N : ℝ) = (trials k N : ℝ) - 100 * (k : ℝ) := by
  have h := failures_pos (k := k) hN
  unfold failures at h ⊢
  rw [Nat.cast_sub (by omega), Nat.cast_mul]
  norm_num

private theorem profile_eq_log_weight {k N : ℕ} (hk : 0 < k) (hN : 100 ≤ N) :
    profile (sample k) N = (100 * (k : ℝ)) * log (100 * k) +
      log ((numerator k N : ℝ) / denominator k N) := by
  have hn : 0 < (N : ℝ) := by exact_mod_cast (show 0 < N by omega)
  have hB : 0 < (trials k N : ℝ) := by exact_mod_cast trials_pos (k := k) hN
  have hF : 0 < (failures k N : ℝ) := by exact_mod_cast failures_pos (k := k) hN
  have hS : 0 < (100 : ℝ) * k := by positivity
  have hC : 0 < (N.choose 100 : ℝ) := by exact_mod_cast Nat.choose_pos hN
  have hp : mean (sample k) / N = 100 * (k : ℝ) / trials k N := by
    norm_num [mean_sample, trials, div_mul_eq_div_div]
  have hq : 1 - mean (sample k) / N = (failures k N : ℝ) / trials k N := by
    rw [hp, cast_failures hN, sub_div, div_self hB.ne']
  rw [profile_eq_binomial_logLik _ (Nat.succ_pos _) (mean_pos hk) (by omega)
    ((feasible_sample hk).2 hN)]
  rw [sum_sample k (fun j ↦ log (N.choose j : ℝ) +
    (j : ℝ) * log (mean (sample k) / N) + ((N : ℝ) - j) * log (1 - mean (sample k) / N)),
    hq, hp]
  simp only [Nat.choose_zero_right, Nat.cast_one, log_one, Nat.cast_zero, Nat.cast_ofNat,
    zero_mul, zero_add, sub_zero, nsmul_eq_mul, numerator, denominator, Nat.cast_mul,
    Nat.cast_pow, ← Nat.choose_eq_fast_choose]
  rw [log_div hS.ne' hB.ne', log_div hF.ne' hB.ne', log_div (by positivity) (by positivity),
    log_mul (by positivity : (N.choose 100 : ℝ) ^ k ≠ 0)
      (by positivity : (failures k N : ℝ) ^ failures k N ≠ 0)]
  simp only [log_pow, cast_failures hN, trials, Nat.cast_mul, Nat.cast_add, Nat.cast_one]
  ring

private def crossLt (k A B : ℕ) : Prop :=
  numerator k A * denominator k B < numerator k B * denominator k A

private instance (k A B : ℕ) : Decidable (crossLt k A B) :=
  inferInstanceAs
    (Decidable (numerator k A * denominator k B < numerator k B * denominator k A))

private theorem profile_lt_of_crossLt {k A B : ℕ} (hk : 0 < k)
    (hA : 100 ≤ A) (hB : 100 ≤ B) (h : crossLt k A B) :
    profile (sample k) A < profile (sample k) B := by
  have hn (N : ℕ) (hN : 100 ≤ N) : 0 < (numerator k N : ℝ) := by
    have hc : 0 < (N.choose 100 : ℝ) := by exact_mod_cast Nat.choose_pos hN
    have hf : 0 < (failures k N : ℝ) := by exact_mod_cast failures_pos (k := k) hN
    simp only [numerator, Nat.cast_mul, Nat.cast_pow, ← Nat.choose_eq_fast_choose]
    positivity
  have hd (N : ℕ) (hN : 100 ≤ N) : 0 < (denominator k N : ℝ) := by
    have ht : 0 < (trials k N : ℝ) := by exact_mod_cast trials_pos (k := k) hN
    simp only [denominator, Nat.cast_pow]
    positivity
  rw [profile_eq_log_weight hk hA, profile_eq_log_weight hk hB]
  apply add_lt_add_of_le_of_lt le_rfl
  apply log_lt_log (div_pos (hn A hA) (hd A hA))
  apply (div_lt_div_iff₀ (hd A hA) (hd B hB)).2
  unfold crossLt at h
  exact_mod_cast h

/-- Both witnesses have positive variance strictly below the empirical mean. -/
theorem underdispersed_samples :
    (0 < variance (sample 177) ∧ variance (sample 177) < mean (sample 177)) ∧
    (0 < variance (sample 178) ∧ variance (sample 178) < mean (sample 178)) := by
  norm_num [variance_sample, mean_sample]

private theorem lt177 {A B : ℕ} (hA : 100 ≤ A) (hB : 100 ≤ B)
    (h : crossLt 177 A B) : profile (sample 177) A < profile (sample 177) B :=
  profile_lt_of_crossLt (by decide) hA hB h

private theorem lt178 {A B : ℕ} (hA : 100 ≤ A) (hB : 100 ≤ B)
    (h : crossLt 178 A B) : profile (sample 178) A < profile (sample 178) B :=
  profile_lt_of_crossLt (by decide) hA hB h

private theorem band_177 : ∀ i : Fin 22, crossLt 177 (i.val + 104) (i.val + 103) := by
  decide +kernel

private theorem band_178 : ∀ i : Fin 22, crossLt 178 (i.val + 104) (i.val + 103) := by
  decide +kernel

/-- Size 100 is a strict endpoint peak, and the strict interior peak is higher. -/
theorem peaks_177 :
    profile (sample 177) 101 < profile (sample 177) 100 ∧
    profile (sample 177) 101 < profile (sample 177) 102 ∧
    profile (sample 177) 102 < profile (sample 177) 103 ∧
    profile (sample 177) 104 < profile (sample 177) 103 ∧
    profile (sample 177) 100 < profile (sample 177) 103 := by
  refine ⟨lt177 (by decide) (by decide) ?_, lt177 (by decide) (by decide) ?_,
    lt177 (by decide) (by decide) ?_, lt177 (by decide) (by decide) (band_177 0),
    lt177 (by decide) (by decide) ?_⟩ <;> decide +kernel

/-- One additional observation makes the strict endpoint peak the higher peak. -/
theorem peaks_178 :
    profile (sample 178) 101 < profile (sample 178) 100 ∧
    profile (sample 178) 101 < profile (sample 178) 102 ∧
    profile (sample 178) 103 < profile (sample 178) 102 ∧
    profile (sample 178) 102 < profile (sample 178) 100 := by
  refine ⟨lt178 (by decide) (by decide) ?_, lt178 (by decide) (by decide) ?_,
    lt178 (by decide) (by decide) ?_, lt178 (by decide) (by decide) ?_⟩ <;> decide +kernel

/-- Natural grid moments on the integers from 0 through 99. -/
private def moment (d : ℕ) : ℕ := ((List.range 100).map fun j ↦ j ^ d).sum

private theorem sum_list_range {R : Type*} [AddCommMonoid R] (f : ℕ → R) (N : ℕ) :
    ((List.range N).map f).sum = ∑ j ∈ range N, f j := by
  induction N with
  | zero => simp
  | succ N ih => simp [List.range_succ, Finset.sum_range_succ, ih]

private theorem cast_moment (d : ℕ) :
    (moment d : ℝ) = ∑ j ∈ range 100, (j : ℝ) ^ d := by
  rw [moment, sum_list_range]
  push_cast
  rfl

private def coeff (k i : ℕ) : ℚ :=
  ((k : ℚ) + 1) * (100 * (k : ℚ) / (k + 1)) ^ (i + 2) / ((i : ℚ) + 2) -
    (k : ℚ) * moment (i + 1)

private theorem cast_coeff (k i : ℕ) :
    (coeff k i : ℝ) =
      ((k : ℝ) + 1) * mean (sample k) ^ (i + 2) / ((i : ℝ) + 2) -
        (k : ℝ) * moment (i + 1) := by
  unfold coeff
  rw [mean_sample]
  push_cast
  rfl

/-- Lower bound on the inverse-size derivative using `K` series terms.
Negative coefficients and the grid remainder are bounded at inverse size
`1 / T`. Higher positive coefficients are dropped. -/
private def tailMargin (k K T : ℕ) : ℚ :=
  coeff k 0 -
    ((List.range (K - 1)).map fun i ↦ max 0 (-coeff k (i + 1)) / (T : ℚ) ^ (i + 1)).sum -
    (k : ℚ) * moment (K + 1) / ((T : ℚ) ^ K * (1 - 99 / (T : ℚ)))

private theorem cast_tailMargin (k K T : ℕ) :
    (tailMargin k K T : ℝ) =
      (coeff k 0 : ℝ) -
        (∑ i ∈ range (K - 1), max 0 (-(coeff k (i + 1) : ℝ)) / (T : ℝ) ^ (i + 1)) -
        (k : ℝ) * moment (K + 1) / ((T : ℝ) ^ K * (1 - 99 / (T : ℝ))) := by
  rw [tailMargin, sum_list_range]
  push_cast
  rfl

private theorem entropy_div_deriv (μ t : ℝ) (ht : 0 < t) (hm : μ * t < 1) :
    HasDerivAt (fun u : ℝ ↦ entropyRemainder (μ * u) / u)
      ((-log (1 - μ * t) - μ * t) / t ^ 2) t := by
  have hp : 0 < 1 - μ * t := sub_pos.mpr hm
  have hl := (((hasDerivAt_id t).const_mul μ).const_sub 1).log hp.ne'
  have hi := (hasDerivAt_id t).inv ht.ne'
  have hd := ((hi.sub_const μ).mul hl).const_add μ
  have he : (fun u : ℝ ↦ entropyRemainder (μ * u) / u) =ᶠ[nhds t]
      (fun u : ℝ ↦ μ + (u⁻¹ - μ) * log (1 - μ * u)) := by
    filter_upwards [eventually_ne_nhds ht.ne'] with u hu
    unfold entropyRemainder
    field_simp
    ring
  convert hd.congr_of_eventuallyEq he using 1
  simp only [Pi.inv_apply, id_eq]
  field_simp [hp.ne', ht.ne']
  ring

private theorem inverseProfile_deriv (k : ℕ) {t : ℝ} (ht : 0 < t) (ht125 : t ≤ 1 / 125) :
    HasDerivAt (inverseProfile (sample k))
      (((k : ℝ) + 1) * ((-log (1 - mean (sample k) * t) - mean (sample k) * t) / t ^ 2) -
        (k : ℝ) * ∑ j ∈ range 100, (j : ℝ) / (1 - (j : ℝ) * t)) t := by
  have hμ : mean (sample k) * t < 1 := by
    calc
      _ < 100 * t := mul_lt_mul_of_pos_right (mean_lt_100 k) ht
      _ ≤ 100 * (1 / 125) := mul_le_mul_of_nonneg_left ht125 (by norm_num)
      _ < 1 := by norm_num
  have hj (j : ℕ) (hj : j ∈ range 100) : 0 < 1 - (j : ℝ) * t := by
    have hjr : (j : ℝ) ≤ 99 := by exact_mod_cast (Nat.le_of_lt_succ (mem_range.mp hj))
    have h := mul_le_mul hjr ht125 ht.le (by norm_num : 0 ≤ (99 : ℝ))
    linarith
  have hs : HasDerivAt (fun u : ℝ ↦ ∑ j ∈ range 100, log (1 - (j : ℝ) * u))
      (∑ j ∈ range 100, -((j : ℝ) / (1 - (j : ℝ) * t))) t := by
    apply HasDerivAt.fun_sum
    intro j h
    simpa only [id_eq, neg_div, mul_one] using
      (((hasDerivAt_id t).const_mul (j : ℝ)).const_sub 1).log (hj j h).ne'
  have heq (u : ℝ) : inverseProfile (sample k) u =
      poissonLogLik (sample k) + (k : ℝ) * (∑ j ∈ range 100, log (1 - (j : ℝ) * u)) +
        ((k : ℝ) + 1) * (entropyRemainder (mean (sample k) * u) / u) := by
    unfold inverseProfile
    rw [sum_sample k (fun x ↦ ∑ j ∈ range x, log (1 - (j : ℝ) * u))]
    simp only [range_zero, sum_empty, zero_add, nsmul_eq_mul, Nat.cast_add, Nat.cast_one]
  rw [funext heq]
  convert (((hs.const_mul (k : ℝ)).const_add (poissonLogLik (sample k))).add
    ((entropy_div_deriv _ t ht hμ).const_mul ((k : ℝ) + 1))) using 1
  rw [sum_neg_distrib]
  ring

private theorem log_series_lower {μ t : ℝ} (hμ : 0 ≤ μ) (ht : 0 < t)
    (h : μ * t < 1) (K : ℕ) :
    (∑ i ∈ range K, μ ^ (i + 2) / ((i : ℝ) + 2) * t ^ i) ≤
      (-log (1 - μ * t) - μ * t) / t ^ 2 := by
  have hz : 0 ≤ μ * t := mul_nonneg hμ ht.le
  have hs := (hasSum_nat_add_iff' 1).mpr (hasSum_pow_div_log_of_abs_lt_one (x := μ * t)
    (by rwa [abs_of_nonneg hz]))
  simp only [sum_range_one, zero_add, pow_one, Nat.cast_zero, div_one] at hs
  have hb := hs.summable.sum_le_tsum (range K) (fun i _ ↦ by positivity)
  rw [hs.tsum_eq] at hb
  apply (le_div_iff₀ (by positivity)).2
  rw [sum_mul]
  convert hb using 1
  apply sum_congr rfl
  intro i _
  simp only [Nat.cast_add, Nat.cast_one, mul_pow, pow_add t i 2]
  ring

private theorem reciprocal_expand {x t : ℝ} (h : 1 - x * t ≠ 0) (K : ℕ) :
    x / (1 - x * t) =
      (∑ i ∈ range K, x ^ (i + 1) * t ^ i) + x ^ (K + 1) * t ^ K / (1 - x * t) := by
  induction K with
  | zero => simp
  | succ K ih =>
    rw [sum_range_succ, pow_succ x (K + 1), pow_succ t K]
    rw [ih]
    field_simp
    ring

private theorem grid_upper {t : ℝ} (ht : 0 ≤ t) (h : 0 < 1 - 99 * t) (K : ℕ) :
    (∑ j ∈ range 100, (j : ℝ) / (1 - (j : ℝ) * t)) ≤
      (∑ i ∈ range K, (moment (i + 1) : ℝ) * t ^ i) +
        (moment (K + 1) : ℝ) * t ^ K / (1 - 99 * t) := by
  calc
    _ ≤ ∑ j ∈ range 100, ((∑ i ∈ range K, (j : ℝ) ^ (i + 1) * t ^ i) +
        (j : ℝ) ^ (K + 1) * t ^ K / (1 - 99 * t)) := by
      apply sum_le_sum
      intro j hj
      have hjr : (j : ℝ) ≤ 99 := by exact_mod_cast (Nat.le_of_lt_succ (mem_range.mp hj))
      have hjt := mul_le_mul_of_nonneg_right hjr ht
      have hden : 1 - 99 * t ≤ 1 - (j : ℝ) * t := by linarith
      rw [reciprocal_expand (h.trans_le hden).ne' K]
      exact add_le_add le_rfl
        (div_le_div_of_nonneg_left (by positivity) h hden)
    _ = _ := by
      simp only [sum_add_distrib, cast_moment, div_eq_mul_inv, sum_mul]
      rw [sum_comm]

private theorem tail_derivative_pos {k K : ℕ} (hk : 0 < k) (hK : 0 < K)
    (hmargin : 0 < tailMargin k K 125) {t : ℝ} (ht : 0 < t) (ht125 : t ≤ 1 / 125) :
    0 < deriv (inverseProfile (sample k)) t := by
  have hμ : mean (sample k) * t < 1 := by
    have h := mul_lt_mul_of_pos_right (mean_lt_100 k) ht
    linarith
  have hden0 : (0 : ℝ) < 1 - 99 / 125 := by norm_num
  have hden : 1 - 99 / 125 ≤ 1 - 99 * t := by linarith
  have hl := log_series_lower (mean_pos hk).le ht hμ K
  have hg := grid_upper ht.le (hden0.trans_le hden) K
  have hcombined :
      (∑ i ∈ range K, (coeff k i : ℝ) * t ^ i) -
          (k : ℝ) * moment (K + 1) * t ^ K / (1 - 99 * t) ≤
        deriv (inverseProfile (sample k)) t := by
    rw [(inverseProfile_deriv k ht ht125).deriv]
    refine le_trans ?_ (sub_le_sub (mul_le_mul_of_nonneg_left hl (by positivity))
      (mul_le_mul_of_nonneg_left hg (by positivity)))
    have hsum : (∑ i ∈ range K, (coeff k i : ℝ) * t ^ i) =
        ((k : ℝ) + 1) * (∑ i ∈ range K, mean (sample k) ^ (i + 2) / ((i : ℝ) + 2) * t ^ i) -
          (k : ℝ) * (∑ i ∈ range K, (moment (i + 1) : ℝ) * t ^ i) := by
      rw [Finset.mul_sum, Finset.mul_sum, ← sum_sub_distrib]
      apply sum_congr rfl
      intro i _
      rw [cast_coeff]
      ring
    rw [hsum]
    apply le_of_eq
    ring
  have hfinite : (coeff k 0 : ℝ) -
      (∑ i ∈ range (K - 1), max 0 (-(coeff k (i + 1) : ℝ)) / (125 : ℝ) ^ (i + 1)) ≤
        ∑ i ∈ range K, (coeff k i : ℝ) * t ^ i := by
    have hsplit : (∑ i ∈ range K, (coeff k i : ℝ) * t ^ i) =
        (∑ i ∈ range (K - 1), (coeff k (i + 1) : ℝ) * t ^ (i + 1)) + coeff k 0 := by
      conv_lhs => rw [show K = (K - 1) + 1 by omega, sum_range_succ']
      simp
    rw [hsplit, add_comm _ (coeff k 0 : ℝ), ← sub_neg_eq_add, ← sum_neg_distrib]
    refine sub_le_sub_left (sum_le_sum fun i _ ↦ ?_) _
    rw [← neg_mul, div_eq_mul_inv, ← inv_pow]
    by_cases hc : 0 ≤ -(coeff k (i + 1) : ℝ)
    · rw [max_eq_right hc]
      exact mul_le_mul_of_nonneg_left
        (pow_le_pow_left₀ ht.le (by simpa only [one_div] using ht125) _) hc
    · exact (mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge hc) (by positivity)).trans
        (by positivity)
  have hrest : (k : ℝ) * moment (K + 1) * t ^ K / (1 - 99 * t) ≤
      (k : ℝ) * moment (K + 1) / ((125 : ℝ) ^ K * (1 - 99 / 125)) := by
    calc
      _ ≤ (k : ℝ) * moment (K + 1) * (1 / 125 : ℝ) ^ K / (1 - 99 / 125) := by
        exact div_le_div₀ (by positivity)
          (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ ht.le ht125 _) (by positivity)) hden0 hden
      _ = _ := by
        rw [div_mul_eq_div_div, div_eq_mul_inv ((k : ℝ) * moment (K + 1)),
          ← inv_pow, ← one_div]
  have hm : (0 : ℝ) < (tailMargin k K 125 : ℝ) := by exact_mod_cast hmargin
  rw [cast_tailMargin] at hm
  exact hm.trans_le ((sub_le_sub hfinite hrest).trans hcombined)

private theorem tail_margin_177 : 0 < tailMargin 177 24 125 := by decide +kernel
private theorem tail_margin_178 : 0 < tailMargin 178 24 125 := by decide +kernel

private theorem tail_strictAnti {k : ℕ} (hk : 0 < k) (hm : 0 < tailMargin k 24 125) :
    StrictAntiOn (profile (sample k)) (Set.Ici 125) := by
  have hmono : StrictMonoOn (inverseProfile (sample k)) (Set.Ioc (0 : ℝ) (1 / 125)) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioc _ _)
    · exact fun t ht ↦ (inverseProfile_deriv k ht.1 ht.2).continuousAt.continuousWithinAt
    · intro t ht
      have h := interior_subset ht
      exact tail_derivative_pos hk (by decide) hm h.1 h.2
  intro A hA B hB hAB
  have ha : (125 : ℝ) ≤ (A : ℝ) := by exact_mod_cast (show 125 ≤ A from hA)
  have hb : (125 : ℝ) ≤ (B : ℝ) := by exact_mod_cast (show 125 ≤ B from hB)
  have hAB' : (A : ℝ) < (B : ℝ) := by exact_mod_cast hAB
  have hmem (z : ℝ) (hz : 125 ≤ z) : z⁻¹ ∈ Set.Ioc (0 : ℝ) (1 / 125) := by
    refine ⟨inv_pos.mpr (by linarith), ?_⟩
    rw [one_div]
    exact inv_anti₀ (by norm_num) hz
  exact hmono (hmem _ hb) (hmem _ ha) (inv_lt_inv₀ (by linarith) (by linarith) |>.2 hAB')

/-- Both integer profiles are strictly decreasing on the ray from 125 onward. -/
theorem decreasing_tails :
    StrictAntiOn (profile (sample 177)) (Set.Ici 125) ∧
    StrictAntiOn (profile (sample 178)) (Set.Ici 125) :=
  ⟨tail_strictAnti (by decide) tail_margin_177, tail_strictAnti (by decide) tail_margin_178⟩

private theorem decreasing_of_band {k : ℕ} (hk : 0 < k)
    (hband : ∀ i : Fin 22, crossLt k (i.val + 104) (i.val + 103))
    (htail : StrictAntiOn (profile (sample k)) (Set.Ici 125)) :
    StrictAntiOn (profile (sample k)) (Set.Ici 103) := by
  apply strictAntiOn_of_succ_lt Set.ordConnected_Ici
  intro N _ hN _
  change profile (sample k) (N + 1) < profile (sample k) N
  change 103 ≤ N at hN
  by_cases h : 125 ≤ N
  · exact htail h (by omega : 125 ≤ N + 1) (Nat.lt_succ_self _)
  · let i : Fin 22 := ⟨N - 103, by omega⟩
    have h₁ : i.val + 104 = N + 1 := by dsimp [i]; omega
    have h₂ : i.val + 103 = N := by dsimp [i]; omega
    simpa only [h₁, h₂] using profile_lt_of_crossLt hk
      (A := i.val + 104) (B := i.val + 103) (by omega) (by omega) (hband i)

/-- The first profile decreases from 103 and the second decreases from 102. -/
theorem decreasing_after_peaks :
    StrictAntiOn (profile (sample 177)) (Set.Ici 103) ∧
    StrictAntiOn (profile (sample 178)) (Set.Ici 102) := by
  refine ⟨decreasing_of_band (by decide) band_177 decreasing_tails.1, ?_⟩
  have h := decreasing_of_band (by decide) band_178 decreasing_tails.2
  apply strictAntiOn_of_succ_lt Set.ordConnected_Ici
  intro N _ hN _
  change 102 ≤ N at hN
  change profile (sample 178) (N + 1) < profile (sample 178) N
  rcases hN.eq_or_lt with he | hl
  · simpa only [← he] using peaks_178.2.2.1
  · exact h hl (by omega : 103 ≤ N + 1) (Nat.lt_succ_self _)

private theorem dominates_177 (N : ℕ) (hN : N ∈ feasible (sample 177)) (hne : N ≠ 103) :
    profile (sample 177) N < profile (sample 177) 103 := by
  have h := (feasible_sample (k := 177) (by decide)).1 hN
  by_cases hl : N < 103
  · interval_cases N
    · exact peaks_177.2.2.2.2
    · exact peaks_177.1.trans peaks_177.2.2.2.2
    · exact peaks_177.2.2.1
  · exact decreasing_after_peaks.1 (by decide : 103 ≤ 103)
      (by omega : 103 ≤ N) (by omega)

private theorem dominates_178 (N : ℕ) (hN : N ∈ feasible (sample 178)) (hne : N ≠ 100) :
    profile (sample 178) N < profile (sample 178) 100 := by
  have h := (feasible_sample (k := 178) (by decide)).1 hN
  by_cases hl : N ≤ 102
  · have h101 : 101 ≤ N := by omega
    interval_cases N
    · exact peaks_178.1
    · exact peaks_178.2.2.2
  · exact (decreasing_after_peaks.2 (by decide : 102 ≤ 102)
      (by omega : 102 ≤ N) (by omega)).trans peaks_178.2.2.2

private theorem joint_argmax_of_finite_scan {k A : ℕ} (hk : 0 < k) (hA : 100 ≤ A)
    (hv : variance (sample k) < mean (sample k))
    (hstrict : ∀ N ∈ feasible (sample k), N ≠ A →
      profile (sample k) N < profile (sample k) A) :
    {q ∈ parameterDomain | IsMaxOn
      (fun q ↦ Discrete.Binomial.sampleLikelihood (sample k) q.1 q.2) parameterDomain q} =
      {(A, mean (sample k) / A)} := by
  classical
  let x := sample k
  let L := fun q : ℕ × ℝ ↦ Discrete.Binomial.sampleLikelihood x q.1 q.2
  let W := {q ∈ parameterDomain | IsMaxOn L parameterDomain q}
  obtain ⟨B, _, _, hscan⟩ :=
    ((MC2Binomial.all_free_finite_comparison (Nat.succ_pos k) x).2.2 (mean_pos hk)).2 hv
  let C := max (B + 1) (⌈max (mean x)
    (((k + 1 : ℕ) : ℝ) * (mean x) ^ 2 / (profile x B - poissonLogLik x))⌉₊ + 1)
  let G := {N ∈ feasible x | N < C}
  change G.Finite ∧ G.Nonempty ∧
    W = (fun N : ℕ ↦ (N, mean x / N)) '' {N ∈ G | IsMaxOn (profile x) G N} at hscan
  obtain ⟨hfin, hne, hgraph⟩ := hscan
  obtain ⟨N, hN, hNmax⟩ :=
    Finset.exists_max_image hfin.toFinset (profile x) (hfin.toFinset_nonempty.2 hne)
  have hW : W.Nonempty := by
    rw [hgraph]
    exact ⟨_, N, ⟨hfin.mem_toFinset.1 hN, fun _ h ↦ hNmax _ (hfin.mem_toFinset.2 h)⟩, rfl⟩
  have hAr : (100 : ℝ) ≤ (A : ℝ) := by exact_mod_cast hA
  have hAp : (A, mean x / A) ∈ parameterDomain := by
    refine ⟨Set.mem_univ _, ?_⟩
    exact ⟨div_nonneg (mean_pos hk).le (Nat.cast_nonneg _),
      (div_le_one (by linarith)).2 ((mean_lt_100 k).le.trans hAr)⟩
  have hone : ∀ q ∈ W, q = (A, mean x / A) := by
    intro q hq
    have hq' := hq
    rw [hgraph] at hq'
    obtain ⟨M, hM, rfl⟩ := hq'
    have hMf : M ∈ feasible x := hM.1.1
    suffices M = A by subst M; rfl
    by_contra hMA
    have hc : L (A, mean x / A) ≤ L (M, mean x / M) := hq.2 hAp
    dsimp [L] at hc
    rw [← exp_profile_eq_sampleLikelihood x (Nat.succ_pos k) (mean_pos hk)
      ((feasible_sample hk).2 hA),
      ← exp_profile_eq_sampleLikelihood x (Nat.succ_pos k) (mean_pos hk) hMf] at hc
    exact (hstrict M hMf hMA).not_ge (exp_le_exp.mp hc)
  change W = _
  ext q
  constructor
  · exact fun hq ↦ Set.mem_singleton_iff.2 (hone q hq)
  · intro hq
    obtain ⟨p, hp⟩ := hW
    rwa [Set.mem_singleton_iff.1 hq, ← hone p hp]

/-- The sample of length 178 has exactly one joint maximizing pair. -/
theorem joint_maximizers_177 :
    {q ∈ parameterDomain | IsMaxOn
      (fun q ↦ Discrete.Binomial.sampleLikelihood (sample 177) q.1 q.2) parameterDomain q} =
      {((103 : ℕ), (8850 / 9167 : ℝ))} := by
  rw [joint_argmax_of_finite_scan (k := 177) (A := 103) (by decide) (by decide)
    underdispersed_samples.1.2 dominates_177]
  norm_num [mean_sample]

/-- The sample of length 179 has exactly one joint maximizing pair. -/
theorem joint_maximizers_178 :
    {q ∈ parameterDomain | IsMaxOn
      (fun q ↦ Discrete.Binomial.sampleLikelihood (sample 178) q.1 q.2) parameterDomain q} =
      {((100 : ℕ), (178 / 179 : ℝ))} := by
  rw [joint_argmax_of_finite_scan (k := 178) (A := 100) (by decide) (by decide)
    underdispersed_samples.2.2 dominates_178]
  norm_num [mean_sample]

/-- A forward difference on the integer size grid. -/
noncomputable def increment {n : ℕ} (x : Fin n → ℕ) (N : ℕ) : ℝ :=
  profile x (N + 1) - profile x N

/-- Three ordered increments with alternating strict signs give two sign changes. -/
def TwoSignChanges {n : ℕ} (x : Fin n → ℕ) : Prop :=
  ∃ A ∈ feasible x, ∃ B ∈ feasible x, ∃ C ∈ feasible x,
    A < B ∧ B < C ∧
      ((increment x A < 0 ∧ 0 < increment x B ∧ increment x C < 0) ∨
       (0 < increment x A ∧ increment x B < 0 ∧ 0 < increment x C))

/-- An underdispersed integer profile can have two strict sign changes. -/
theorem not_at_most_one_sign_change :
    ¬ (∀ (n : ℕ) (x : Fin n → ℕ), 0 < variance x → variance x < mean x →
      ¬ TwoSignChanges x) := by
  intro h
  apply h 178 (sample 177) underdispersed_samples.1.1 underdispersed_samples.1.2
  refine ⟨100, (feasible_sample (by decide)).2 (by decide),
    101, (feasible_sample (by decide)).2 (by decide),
    103, (feasible_sample (by decide)).2 (by decide), by decide, by decide, Or.inl ?_⟩
  exact ⟨sub_neg.mpr peaks_177.1, sub_pos.mpr peaks_177.2.1, sub_neg.mpr peaks_177.2.2.2.1⟩

/-- Feasible sizes that weakly dominate every feasible immediate neighbor. -/
def neighborSizes {n : ℕ} (x : Fin n → ℕ) : Set ℕ :=
  {N ∈ feasible x | ∀ M ∈ feasible x,
    (M + 1 = N ∨ N + 1 = M) → profile x M ≤ profile x N}

/-- For both samples the lower of the two strict peaks passes the neighbor rule. -/
theorem losing_peaks_pass_neighbor_rule :
    100 ∈ neighborSizes (sample 177) ∧ 102 ∈ neighborSizes (sample 178) := by
  refine ⟨⟨(feasible_sample (by decide)).2 (by decide), ?_⟩,
    ⟨(feasible_sample (by decide)).2 (by decide), ?_⟩⟩
  · intro M hM hstep
    have h := (feasible_sample (by decide)).1 hM
    have he : M = 101 := by omega
    simpa only [he] using peaks_177.1.le
  · intro M _ hstep
    rcases hstep with h | h
    · have he : M = 101 := by omega
      simpa only [he] using peaks_178.2.1.le
    · simpa only [← h] using peaks_178.2.2.1.le

/-- The neighbor rule can admit feasible sizes below the global maximum. -/
theorem not_neighbor_rule_argmax :
    ¬ (∀ (n : ℕ) (x : Fin n → ℕ), 0 < variance x → variance x < mean x →
      neighborSizes x = {N ∈ feasible x | IsMaxOn (profile x) (feasible x) N}) := by
  intro h
  have h100 := losing_peaks_pass_neighbor_rule.1
  rw [h 178 (sample 177) underdispersed_samples.1.1 underdispersed_samples.1.2] at h100
  exact peaks_177.2.2.2.2.not_ge (h100.2 ((feasible_sample (by decide)).2
    (by decide) : 103 ∈ feasible (sample 177)))

end UnivariateML.BP1BinomialPeaks
end
