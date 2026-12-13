module

public import UnivariateML.Family.BinomialSize
import Mathlib.Tactic

set_option linter.style.header false

/-!
# An integer search interval for the all-free binomial

For a positive dispersion gap g = μ − v and maximum m, the log likelihood
decreases strictly beyond max(m, m μ²/g). In inverse size t the log factors
cost at most the second factorial moment divided by 2(1 − mt) per observation,
while the entropy term contributes at least μ²/2.

## Deviations

This gives a second cutoff alongside the strict Poisson witness in MC2.
The rational scan is an exact specification. No efficiency claim is made.
-/

@[expose] public section

open Finset Real

namespace UnivariateML.BinomialSize

variable {n : ℕ} (x : Fin n → ℕ)

def rationalMean : ℚ := (∑ i, (x i : ℚ)) / n

def rationalVariance : ℚ := (∑ i, ((x i : ℚ) - rationalMean x) ^ 2) / n

/-- The likelihood at p = μ/N. Use on feasible sizes with positive mean. -/
def rationalProfile (N : ℕ) : ℚ :=
  let p := rationalMean x / N
  ∏ i, (N.choose (x i) : ℚ) * p ^ (x i) * (1 - p) ^ (N - x i)

/-- Inclusive upper endpoint for a finite exact scan on underdispersed samples. -/
def scanBound : ℕ :=
  let m := univ.sup x
  max m ⌊(m : ℚ) * rationalMean x ^ 2 / (rationalMean x - rationalVariance x)⌋₊ + 1

/-- Retain all ties at the maximum among feasible sizes at most B. -/
def scanSizes (B : ℕ) : Finset ℕ :=
  let G := (range (B + 1)).filter fun N ↦ ∀ i, x i ≤ N
  let best := (G.image (rationalProfile x)).max
  G.filter fun N ↦ best ≤ ↑(rationalProfile x N)

theorem cast_rationalMean : (rationalMean x : ℝ) = mean x := by
  simp [rationalMean, mean]

theorem cast_rationalVariance : (rationalVariance x : ℝ) = variance x := by
  simp [rationalVariance, variance, cast_rationalMean]

theorem cast_rationalProfile (hn : 0 < n) (hμ : 0 < mean x) {N : ℕ} (hN : N ∈ feasible x) :
    (rationalProfile x N : ℝ) = exp (profile x N) := by
  rw [exp_profile_eq_sampleLikelihood x hn hμ hN]
  simp [rationalProfile, Discrete.Binomial.sampleLikelihood, cast_rationalMean]

theorem scanSizes_eq (hn : 0 < n) (hμ : 0 < mean x) (B : ℕ) :
    (↑(scanSizes x B) : Set ℕ) =
      {N ∈ feasible x | N ≤ B ∧ IsMaxOn (profile x) {M ∈ feasible x | M ≤ B} N} := by
  have cmp {M N : ℕ} (hM : M ∈ feasible x) (hN : N ∈ feasible x) :
      rationalProfile x M ≤ rationalProfile x N ↔ profile x M ≤ profile x N := by
    rw [← Rat.cast_le (K := ℝ), cast_rationalProfile x hn hμ hM,
      cast_rationalProfile x hn hμ hN, exp_le_exp]
  ext N
  simp only [Finset.mem_coe, scanSizes, mem_filter, mem_range, Nat.lt_succ_iff,
    Finset.max_le_iff, forall_mem_image, WithBot.coe_le_coe, Set.mem_ofPred_eq]
  exact ⟨fun ⟨⟨hB, hN⟩, h⟩ ↦ ⟨hN, hB, fun ⦃M⦄ hM ↦
    (cmp hM.1 hN).mp (h ⟨hM.2, hM.1⟩)⟩,
    fun ⟨hN, hB, h⟩ ↦ ⟨⟨hB, hN⟩, fun ⦃M⦄ hM ↦
      (cmp hM.2 hN).mpr (h ⟨hM.2, hM.1⟩)⟩⟩

private theorem entropy_slope {μ u t : ℝ} (hμ : 0 < μ) (hu : 0 < u)
    (hut : u < t) (htμ : μ * t < 1) :
    μ ^ 2 / 2 * (t - u) ≤ entropyRemainder (μ * t) / t - entropyRemainder (μ * u) / u := by
  let a (s : ℝ) (k : ℕ) :=
    μ ^ (k + 2) / (((k : ℝ) + 1) * ((k : ℝ) + 2)) * s ^ (k + 1)
  have hs (s : ℝ) (h : 0 < s) (hle : s ≤ t) :
      HasSum (a s) (entropyRemainder (μ * s) / s) := by
    have hz : |μ * s| < 1 := by
      rw [abs_of_pos (mul_pos hμ h)]
      exact (mul_le_mul_of_nonneg_left hle hμ.le).trans_lt htμ
    convert (entropy_series hz).div_const s using 1
    ext k
    simp only [a, mul_pow, pow_succ s (k + 1)]
    field_simp
  have hd := (hs t (hu.trans hut) le_rfl).sub (hs u hu hut.le)
  have hh := hd.summable.le_tsum 0 (fun k _ ↦ sub_nonneg.mpr
    (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hu.le hut.le (k + 1)) (by positivity)))
  rw [hd.tsum_eq] at hh
  simpa [a, mul_sub] using hh

private theorem log_slope {j m u t : ℝ} (hj : 0 ≤ j) (hm : j ≤ m)
    (hu : 0 < u) (hut : u < t) (htm : m * t < 1) :
    log (1 - j * u) - log (1 - j * t) ≤ j * ((t - u) / (1 - m * t)) := by
  have htm' := (mul_le_mul_of_nonneg_right hm (hu.trans hut).le).trans_lt htm
  have hu' := (mul_le_mul_of_nonneg_left hut.le hj).trans_lt htm'
  have h₁ := sub_pos.mpr hu'
  have h₂ := sub_pos.mpr htm'
  rw [← log_div h₁.ne' h₂.ne']
  refine (log_le_sub_one_of_pos (div_pos h₁ h₂)).trans ?_
  calc
    _ = j * ((t - u) / (1 - j * t)) := by field_simp; ring
    _ ≤ _ := mul_le_mul_of_nonneg_left (div_le_div_of_nonneg_left (sub_nonneg.mpr hut.le)
      (sub_pos.mpr htm) (sub_le_sub_left (mul_le_mul_of_nonneg_right hm (hu.trans hut).le) 1)) hj

private theorem inverseProfile_increasing (hn : 0 < n) (hμ : 0 < mean x)
    {m u t : ℝ} (hx : ∀ i, (x i : ℝ) ≤ m) (hu : 0 < u) (hut : u < t)
    (hmt : m * t < 1) (hμt : mean x * t < 1)
    (hgap : m * mean x ^ 2 * t < mean x - variance x) :
    inverseProfile x u < inverseProfile x t := by
  let R := (t - u) / (1 - m * t)
  have hlog := sum_le_sum (s := univ) fun i _ ↦ sum_le_sum (s := range (x i)) fun j hj ↦
    log_slope (Nat.cast_nonneg j)
      ((Nat.cast_le.mpr (mem_range.mp hj).le).trans (hx i)) hu hut hmt
  simp only [sum_sub_distrib, ← sum_mul, factorialMoment x hn] at hlog
  have hstrict : (variance x + mean x ^ 2 - mean x) * R < mean x ^ 2 * (t - u) := by
    unfold R
    rw [← mul_div_assoc, div_lt_iff₀ (sub_pos.mpr hmt)]
    linarith only [mul_lt_mul_of_pos_right hgap (sub_pos.mpr hut)]
  have h₁ := mul_lt_mul_of_pos_left hstrict (Nat.cast_pos.mpr hn : (0 : ℝ) < n)
  have h₂ := mul_le_mul_of_nonneg_left (entropy_slope hμ hu hut hμt) (Nat.cast_nonneg n)
  dsimp [R] at h₁
  unfold inverseProfile
  linarith only [h₁, h₂, hlog]

theorem scanBound_gt : univ.sup x < scanBound x :=
  Nat.lt_succ_of_le (le_max_left _ _)

/-- Beyond the rational cutoff the log profile is strictly decreasing. -/
theorem profile_strictAnti_tail (hn : 0 < n) (hμ : 0 < mean x)
    (hv : variance x < mean x) : StrictAntiOn (profile x) (Set.Ici (scanBound x)) := by
  intro A hA B _ hAB
  let m := univ.sup x
  have hm : m < A := (scanBound_gt x).trans_le hA
  have hm' : (m : ℝ) < A := by exact_mod_cast hm
  have ha : (0 : ℝ) < A := (Nat.cast_nonneg m).trans_lt hm'
  have hba : (A : ℝ) < B := by exact_mod_cast hAB
  have hx : ∀ i, x i ≤ m := fun i ↦ Finset.le_sup (mem_univ i)
  have hμm : mean x ≤ m := Discrete.avg_le x hx
  have hr : (m : ℚ) * rationalMean x ^ 2 / (rationalMean x - rationalVariance x) < A :=
    (Nat.lt_succ_floor _).trans_le (Nat.cast_le.mpr
      ((Nat.succ_le_succ (le_max_right m _)).trans hA))
  have hr' := (Rat.cast_lt (K := ℝ)).mpr hr
  simp only [Rat.cast_div, Rat.cast_sub, Rat.cast_mul, Rat.cast_pow, Rat.cast_natCast,
    cast_rationalMean, cast_rationalVariance] at hr'
  refine inverseProfile_increasing x hn hμ (m := m) (fun i ↦ by exact_mod_cast hx i)
    (inv_pos.mpr (ha.trans hba)) (by simpa using one_div_lt_one_div_of_lt ha hba) ?_ ?_ ?_
  · exact (div_lt_one ha).mpr hm'
  · exact (div_lt_one ha).mpr (hμm.trans_lt hm')
  · rw [← div_eq_mul_inv, div_lt_iff₀ ha, mul_comm (mean x - variance x)]
    exact (div_lt_iff₀ (sub_pos.mpr hv)).mp hr'

end UnivariateML.BinomialSize
