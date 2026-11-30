module

public import UnivariateML.Family.BinomialSize
public import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus

import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stieltjes representation of the binomial forward difference

The integer profile is `BinomialSize.profile`, the total log likelihood at
the profiled probability. The real forward difference is represented using
the difference of the three survival functions in the peak-count proof.
-/

@[expose] public section

open scoped BigOperators
open Finset Set MeasureTheory Real

namespace UnivariateML.BP2

noncomputable section

open BinomialSize (mean variance feasible profile inverseProfile entropyRemainder)

variable {n : ℕ}

def maxCount (x : Fin n → ℕ) : ℕ := Finset.univ.sup x

def upper (x : Fin n → ℕ) : ℝ := max (maxCount x : ℝ) (mean x + 1)

def tail (a y : ℝ) : ℝ := (Ico 0 a).indicator (fun _ ↦ 1) y

def ramp (a y : ℝ) : ℝ := (Ico 0 a).indicator (fun t ↦ a - t) y

def survival (x : Fin n → ℕ) (y : ℝ) : ℝ := (∑ i, tail (x i) y) / n

def kernel (x : Fin n → ℕ) (y : ℝ) : ℝ :=
  survival x y + ramp 1 y - ramp (mean x + 1) y + ramp (mean x) y

def transform (x : Fin n → ℕ) (z : ℝ) : ℝ :=
  ∫ y : ℝ, kernel x y / (z + 1 - y)

def increment (x : Fin n → ℕ) (N : ℕ) : ℝ := profile x (N + 1) - profile x N

theorem le_maxCount (x : Fin n → ℕ) (i : Fin n) : x i ≤ maxCount x :=
  Finset.le_sup (f := x) (Finset.mem_univ i)

theorem feasible_eq (x : Fin n → ℕ) : feasible x = Ici (maxCount x) := by
  ext N
  exact ⟨fun h ↦ Finset.sup_le fun i _ ↦ h i, fun h i ↦ (le_maxCount x i).trans h⟩

theorem mean_nonneg (x : Fin n → ℕ) : 0 ≤ mean x := by
  unfold mean
  positivity

private theorem mean_mul (x : Fin n → ℕ) (hn : 0 < n) :
    (n : ℝ) * mean x = ∑ i, (x i : ℝ) := by
  rw [mean, mul_div_cancel₀ _ (by exact_mod_cast hn.ne')]

private theorem raw_second (x : Fin n → ℕ) (hn : 0 < n) :
    (∑ i, (x i : ℝ) ^ 2) / n = variance x + mean x ^ 2 := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have h : (∑ i, ((x i : ℝ) - mean x) ^ 2) =
      (∑ i, (x i : ℝ) ^ 2) - 2 * mean x * (∑ i, (x i : ℝ)) + n * mean x ^ 2 := by
    have hc : (∑ _i : Fin n, mean x ^ 2) = n * mean x ^ 2 := by simp [nsmul_eq_mul]
    rw [← hc, Finset.mul_sum, ← sum_sub_distrib, ← sum_add_distrib]
    exact sum_congr rfl fun i _ ↦ by ring
  rw [variance, h, ← mean_mul x hn]
  field_simp
  ring

theorem mean_lt_maxCount (x : Fin n → ℕ) (hn : 0 < n) (hv : 0 < variance x) :
    mean x < maxCount x := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hle (i : Fin n) : (x i : ℝ) ≤ maxCount x := by exact_mod_cast le_maxCount x i
  have hs : (∑ i, ((maxCount x : ℝ) - x i)) =
      n * ((maxCount x : ℝ) - mean x) := by
    rw [sum_sub_distrib, ← mean_mul x hn]
    simp [nsmul_eq_mul, mul_sub]
  have hpos : 0 < ∑ i, ((maxCount x : ℝ) - x i) := by
    refine lt_of_le_of_ne (sum_nonneg fun i _ ↦ sub_nonneg.mpr (hle i)) ?_
    intro he
    have hz (i : Fin n) : (x i : ℝ) = maxCount x := by
      have := (sum_eq_zero_iff_of_nonneg (fun i _ ↦ sub_nonneg.mpr (hle i))).mp
        he.symm i (mem_univ i)
      exact (sub_eq_zero.mp this).symm
    have hm : mean x = maxCount x := by
      rw [hs] at he
      exact (sub_eq_zero.mp ((mul_eq_zero.mp he.symm).resolve_left hn'.ne')).symm
    simp [variance, hz, hm] at hv
  rw [hs] at hpos
  exact sub_pos.mp (pos_of_mul_pos_right hpos hn'.le)

theorem kernel_formula (x : Fin n → ℕ) {y : ℝ} (hy : 0 ≤ y) :
    kernel x y = survival x y + max 0 (1 - y) - min 1 (max 0 (mean x + 1 - y)) := by
  have hr (a : ℝ) : ramp a y = max 0 (a - y) := by
    by_cases h : y < a
    · simp [ramp, hy, h, max_eq_right (sub_nonneg.mpr h.le)]
    · simp [ramp, h, max_eq_left (sub_nonpos.mpr (le_of_not_gt h))]
  unfold kernel
  rw [hr, hr, hr]
  by_cases h : y ≤ mean x
  · rw [max_eq_right (by linarith : 0 ≤ mean x + 1 - y), min_eq_left (by linarith),
      max_eq_right (sub_nonneg.mpr h)]
    ring
  · have h' : mean x ≤ y := le_of_not_ge h
    rw [max_eq_left (sub_nonpos.mpr h'), min_eq_right (max_le (by norm_num) (by linarith))]
    ring

theorem kernel_eq_zero_off (x : Fin n → ℕ) {y : ℝ} (hy : y ∉ Icc 0 (upper x)) :
    kernel x y = 0 := by
  have hu : 1 ≤ upper x := by
    have := mean_nonneg x
    have := le_max_right (maxCount x : ℝ) (mean x + 1)
    unfold upper
    linarith
  have hμ' : mean x + 1 ≤ upper x := le_max_right _ _
  have hμ : mean x ≤ upper x := by linarith
  have hx (i : Fin n) : (x i : ℝ) ≤ upper x :=
    (by exact_mod_cast le_maxCount x i : (x i : ℝ) ≤ maxCount x).trans (le_max_left _ _)
  have hmem (a : ℝ) (ha : a ≤ upper x) : y ∉ Ico 0 a :=
    fun h ↦ hy ⟨h.1, h.2.le.trans ha⟩
  simp [kernel, survival, tail, ramp, hmem 1 hu, hmem (mean x) hμ,
    hmem (mean x + 1) hμ', fun i ↦ hmem _ (hx i)]

private theorem kernel_integral (x : Fin n → ℕ) {φ : ℝ → ℝ}
    (hφ : ContinuousOn φ (Icc 0 (upper x))) :
    Integrable (fun y ↦ kernel x y * φ y) ∧
      (∫ y, kernel x y * φ y) =
        (∑ i, ∫ y in (0 : ℝ)..(x i : ℝ), φ y) / (n : ℝ) +
          (∫ y in (0 : ℝ)..1, (1 - y) * φ y) -
          (∫ y in (0 : ℝ)..(mean x + 1), (mean x + 1 - y) * φ y) +
          (∫ y in (0 : ℝ)..mean x, (mean x - y) * φ y) := by
  have hpart (a : ℝ) (ha : 0 ≤ a) (hb : a ≤ upper x) (ψ : ℝ → ℝ)
      (hψ : ContinuousOn ψ (Icc 0 (upper x))) :
      Integrable ((Ico 0 a).indicator ψ) ∧
        (∫ y, (Ico 0 a).indicator ψ y) = ∫ y in (0 : ℝ)..a, ψ y := by
    refine ⟨(integrable_indicator_iff measurableSet_Ico).mpr
      ((hψ.mono (Icc_subset_Icc_right hb)).integrableOn_Icc.mono_set Ico_subset_Icc_self), ?_⟩
    rw [integral_indicator measurableSet_Ico, integral_Ico_eq_integral_Ioc,
      intervalIntegral.integral_of_le ha]
  have ht (i : Fin n) :
      Integrable (fun y ↦ tail (x i) y * φ y) ∧
        (∫ y, tail (x i) y * φ y) = ∫ y in (0 : ℝ)..(x i : ℝ), φ y := by
    have he (y : ℝ) : tail (x i) y * φ y = (Ico 0 (x i : ℝ)).indicator φ y := by
      by_cases hy : y ∈ Ico 0 (x i : ℝ) <;> simp [tail, hy]
    simp_rw [he]
    exact hpart _ (Nat.cast_nonneg _) ((by exact_mod_cast le_maxCount x i :
      (x i : ℝ) ≤ maxCount x).trans (le_max_left _ _)) φ hφ
  have hr (a : ℝ) (ha : 0 ≤ a) (hb : a ≤ upper x) :
      Integrable (fun y ↦ ramp a y * φ y) ∧
        (∫ y, ramp a y * φ y) = ∫ y in (0 : ℝ)..a, (a - y) * φ y := by
    have he (y : ℝ) : ramp a y * φ y =
        (Ico 0 a).indicator (fun t ↦ (a - t) * φ t) y := by
      by_cases hy : y ∈ Ico 0 a <;> simp [ramp, hy]
    simp_rw [he]
    exact hpart a ha hb _ ((continuousOn_const.sub continuousOn_id).mul hφ)
  have hμ := mean_nonneg x
  have hu : mean x + 1 ≤ upper x := le_max_right _ _
  obtain ⟨h₁, e₁⟩ := hr 1 (by norm_num) (by linarith)
  obtain ⟨h₂, e₂⟩ := hr (mean x + 1) (by linarith) hu
  obtain ⟨h₃, e₃⟩ := hr (mean x) hμ (by linarith)
  have hs : Integrable (fun y ↦ (∑ i, tail (x i) y * φ y) / (n : ℝ)) :=
    (integrable_finsetSum _ (fun i _ ↦ (ht i).1)).div_const _
  have he (y : ℝ) : kernel x y * φ y =
      (∑ i, tail (x i) y * φ y) / (n : ℝ) +
        ramp 1 y * φ y - ramp (mean x + 1) y * φ y + ramp (mean x) y * φ y := by
    simp only [kernel, survival, add_mul, sub_mul, div_mul_eq_mul_div, sum_mul]
  simp_rw [he]
  refine ⟨((hs.add h₁).sub h₂).add h₃, ?_⟩
  have h₁₂ := integral_add hs h₁
  have h₁₂₃ := integral_sub (hs.add h₁) h₂
  have h₁₂₃₄ := integral_add ((hs.add h₁).sub h₂) h₃
  simp only [Pi.add_apply, Pi.sub_apply] at h₁₂₃ h₁₂₃₄
  rw [h₁₂₃₄, h₁₂₃, h₁₂, integral_div, integral_finsetSum _ (fun i _ ↦ (ht i).1), e₁, e₂, e₃]
  have ht_eq (i : Fin n) := (ht i).2
  simp_rw [ht_eq]

private theorem continuousOn_reciprocal {b w : ℝ} (hw : b < w) :
    ContinuousOn (fun y : ℝ ↦ 1 / (w - y)) (Icc 0 b) :=
  continuousOn_const.div (continuousOn_const.sub continuousOn_id)
    fun _ hy ↦ sub_ne_zero.mpr (hy.2.trans_lt hw).ne'

theorem integrable_kernel (x : Fin n → ℕ) : Integrable (kernel x) := by
  simpa using (kernel_integral x (φ := fun _ ↦ 1) continuousOn_const).1

theorem integral_kernel (x : Fin n → ℕ) : (∫ y, kernel x y) = 0 := by
  have hr (a : ℝ) : (∫ y in (0 : ℝ)..a, a - y) = a ^ 2 / 2 := by
    rw [intervalIntegral.integral_sub (f := fun _ : ℝ ↦ a) (g := fun y : ℝ ↦ y)
      intervalIntegrable_const (continuous_id.intervalIntegrable 0 a),
      intervalIntegral.integral_const, integral_id]
    simp
    ring
  have h := (kernel_integral x (φ := fun _ ↦ 1) continuousOn_const).2
  simp_rw [intervalIntegral.integral_const, sub_zero, smul_eq_mul, mul_one, hr] at h
  rw [h, ← show mean x = (∑ i, (x i : ℝ)) / n from rfl]
  ring

theorem first_moment_kernel (x : Fin n → ℕ) (hn : 0 < n) :
    (∫ y, y * kernel x y) = (variance x - mean x) / 2 := by
  have hr (a : ℝ) : (∫ y in (0 : ℝ)..a, (a - y) * y) = a ^ 3 / 6 := by
    simp only [sub_mul, ← pow_two]
    have hi : IntervalIntegrable (fun y : ℝ ↦ a * y) volume 0 a :=
      (continuous_const.mul continuous_id).intervalIntegrable 0 a
    rw [intervalIntegral.integral_sub (g := fun y : ℝ ↦ y ^ 2)
      hi ((continuous_id.pow 2).intervalIntegrable 0 a),
      intervalIntegral.integral_const_mul, integral_id, integral_pow]
    norm_num
    ring
  have h := (kernel_integral x (φ := id) continuousOn_id).2
  simp only [id_eq, integral_id, zero_pow (by decide : 2 ≠ 0), sub_zero, ← sum_div, hr] at h
  rw [show (∫ y, y * kernel x y) = ∫ y, kernel x y * y by simp_rw [mul_comm]]
  rw [show (∑ i : Fin n, (x i : ℝ) ^ 2) / 2 / (n : ℝ) =
    ((∑ i : Fin n, (x i : ℝ) ^ 2) / n) / 2 by ring, raw_second x hn] at h
  rw [h]
  ring

private def H (t : ℝ) : ℝ := t * log t

private theorem integral_reciprocal {a w : ℝ} (ha : 0 ≤ a) (hw : a < w) :
    (∫ y in (0 : ℝ)..a, 1 / (w - y)) = log w - log (w - a) := by
  have hint : IntervalIntegrable (fun y : ℝ ↦ 1 / (w - y)) volume 0 a := by
    apply ContinuousOn.intervalIntegrable
    rw [uIcc_of_le ha]
    exact continuousOn_reciprocal hw
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (f := fun y ↦ -log (w - y))
    (fun y hy ↦ ?_) hint]
  · simp only [sub_zero, sub_neg_eq_add]
    ring
  · rw [uIcc_of_le ha] at hy
    simpa only [Pi.neg_def, id_eq, neg_div, neg_neg, one_div] using
      (((hasDerivAt_id y).const_sub w).log
      (sub_ne_zero.mpr (hy.2.trans_lt hw).ne')).neg

private theorem integral_ramp_reciprocal {a w : ℝ} (ha : 0 ≤ a) (hw : a < w) :
    (∫ y in (0 : ℝ)..a, (a - y) * (1 / (w - y))) =
      a + (a - w) * (log w - log (w - a)) := by
  have hint : IntervalIntegrable (fun y : ℝ ↦ 1 / (w - y)) volume 0 a := by
    apply ContinuousOn.intervalIntegrable
    rw [uIcc_of_le ha]
    exact continuousOn_reciprocal hw
  rw [intervalIntegral.integral_congr (g := fun y ↦ 1 + (a - w) * (1 / (w - y))) ?_,
    intervalIntegral.integral_add intervalIntegrable_const (hint.const_mul _),
    intervalIntegral.integral_const_mul, integral_reciprocal ha hw]
  · simp
  · rw [uIcc_of_le ha]
    intro y hy
    field_simp [sub_ne_zero.mpr (hy.2.trans_lt hw).ne']
    ring

private def differenceFormula (x : Fin n → ℕ) (z : ℝ) : ℝ :=
  (∑ i, (log (z + 1) - log (z + 1 - (x i : ℝ)))) / n +
    (H (z + 1 - mean x) - H (z - mean x)) - (H (z + 1) - H z)

private theorem transform_eq_formula (x : Fin n → ℕ) {z : ℝ} (hz : upper x < z + 1) :
    transform x z = differenceFormula x z := by
  have hu : mean x + 1 ≤ upper x := le_max_right _ _
  have hμ := mean_nonneg x
  have h := (kernel_integral x (continuousOn_reciprocal hz)).2
  have hx (i : Fin n) : (x i : ℝ) < z + 1 :=
    (by exact_mod_cast le_maxCount x i : (x i : ℝ) ≤ maxCount x).trans_lt
      ((le_max_left _ _).trans_lt hz)
  have hi (i : Fin n) := integral_reciprocal (Nat.cast_nonneg (x i)) (hx i)
  simp_rw [hi] at h
  rw [integral_ramp_reciprocal (by norm_num) (by linarith),
    integral_ramp_reciprocal (by linarith : 0 ≤ mean x + 1) (hu.trans_lt hz),
    integral_ramp_reciprocal hμ (by linarith)] at h
  simp only [mul_one_div] at h
  rw [transform, h, differenceFormula]
  have he : z + 1 - (mean x + 1) = z - mean x := by ring
  rw [he, show z + 1 - 1 = z by ring]
  unfold H
  ring

theorem continuousOn_transform (x : Fin n → ℕ) :
    ContinuousOn (transform x) (Ioi (upper x - 1)) := by
  have hu (z : ℝ) (hz : z ∈ Ioi (upper x - 1)) : upper x < z + 1 :=
    sub_lt_iff_lt_add.mp hz
  refine (ContinuousOn.congr (f := differenceFormula x) ?_
    (fun z hz ↦ transform_eq_formula x (hu z hz)))
  unfold differenceFormula H
  have hm : mean x + 1 ≤ upper x := le_max_right _ _
  have hμ := mean_nonneg x
  have hp (z : ℝ) (hz : z ∈ Ioi (upper x - 1)) : 0 < z := by linarith [hu z hz]
  have hlog (a : ℝ) (ha : a ≤ upper x) :
      ContinuousOn (fun z : ℝ ↦ log (z + 1 - a)) (Ioi (upper x - 1)) :=
    ((continuousOn_id.add continuousOn_const).sub continuousOn_const).log
      (fun z hz ↦ sub_ne_zero.mpr (ha.trans_lt (hu z hz)).ne')
  have hi (i : Fin n) : (x i : ℝ) ≤ upper x :=
    (by exact_mod_cast le_maxCount x i : (x i : ℝ) ≤ maxCount x).trans (le_max_left _ _)
  have hl : ContinuousOn (fun z : ℝ ↦ log (z + 1)) (Ioi (upper x - 1)) := by
    simpa using hlog 0 (by linarith)
  have hlogMean : ContinuousOn (fun z : ℝ ↦ log (z - mean x)) (Ioi (upper x - 1)) := by
    simpa only [show ∀ z : ℝ, z + 1 - (mean x + 1) = z - mean x by intro z; ring]
      using hlog (mean x + 1) hm
  have hsum : ContinuousOn
      (fun z : ℝ ↦ (∑ i, (log (z + 1) - log (z + 1 - (x i : ℝ)))) / (n : ℝ))
      (Ioi (upper x - 1)) :=
    (continuousOn_finsetSum _ (fun i _ ↦ hl.sub (hlog _ (hi i)))).div_const _
  have hE : ContinuousOn (fun z : ℝ ↦
      (z + 1 - mean x) * log (z + 1 - mean x) - (z - mean x) * log (z - mean x))
      (Ioi (upper x - 1)) :=
    (((continuousOn_id.add continuousOn_const).sub continuousOn_const).mul
      (hlog (mean x) (by linarith))).sub ((continuousOn_id.sub continuousOn_const).mul hlogMean)
  have hC : ContinuousOn (fun z : ℝ ↦ (z + 1) * log (z + 1) - z * log z)
      (Ioi (upper x - 1)) :=
    ((continuousOn_id.add continuousOn_const).mul hl).sub
      (continuousOn_id.mul (continuousOn_id.log (fun z hz ↦ (hp z hz).ne')))
  exact (hsum.add hE).sub hC

private theorem profile_expanded (x : Fin n → ℕ) (hn : 0 < n) {N : ℕ} (hμ : mean x < N)
    (hx : N ∈ feasible x) :
    profile x N = BinomialSize.poissonLogLik x +
      (∑ i, ∑ j ∈ range (x i), log ((N : ℝ) - j)) +
      (n : ℝ) * (H ((N : ℝ) - mean x) - H N + mean x) := by
  have hN : 0 < (N : ℝ) := (mean_nonneg x).trans_lt hμ
  have ha : 0 < (N : ℝ) - mean x := sub_pos.mpr hμ
  simp only [profile, inverseProfile, entropyRemainder, ← div_eq_mul_inv, div_inv_eq_mul]
  have he (u : ℝ) : 1 - u / (N : ℝ) = ((N : ℝ) - u) / N := by
    field_simp
  have hs : (∑ i, ∑ j ∈ range (x i), log (1 - (j : ℝ) / N)) =
      (∑ i, ∑ j ∈ range (x i), log ((N : ℝ) - j)) - (∑ i, (x i : ℝ)) * log N := by
    rw [sum_mul, ← sum_sub_distrib]
    refine sum_congr rfl fun i _ ↦ ?_
    rw [← show (∑ _j ∈ range (x i), log (N : ℝ)) = (x i : ℝ) * log N by simp [nsmul_eq_mul],
      ← sum_sub_distrib]
    refine sum_congr rfl fun j hj ↦ ?_
    have hj' : (j : ℝ) < N := by exact_mod_cast (mem_range.mp hj).trans_le (hx i)
    rw [he, log_div (sub_pos.mpr hj').ne' hN.ne']
  rw [hs, he, log_div ha.ne' hN.ne', ← mean_mul x hn]
  unfold H
  field_simp
  ring

private theorem sum_adjacent (k : ℕ) {z : ℝ} (hk : (k : ℝ) ≤ z) :
    (∑ j ∈ range k, log (z + 1 - (j : ℝ))) -
      (∑ j ∈ range k, log (z - (j : ℝ))) = log (z + 1) - log (z + 1 - k) := by
  induction k with
  | zero => simp
  | succ k ih =>
    have hk' : (k : ℝ) ≤ z := by push_cast at hk; linarith
    rw [sum_range_succ, sum_range_succ, Nat.cast_succ,
      show z + 1 - ((k : ℝ) + 1) = z - k by ring]
    linarith only [ih hk']

/-- The transform agrees with the forward difference of the existing total profile. -/
theorem increment_eq_transform (x : Fin n → ℕ) {N : ℕ} (hn : 0 < n)
    (hμ : mean x < N) (hx : N ∈ feasible x) :
    increment x N = (n : ℝ) * transform x N := by
  have hNr : (N : ℝ) < (N : ℝ) + 1 := by linarith
  have hmax : (maxCount x : ℝ) ≤ N := by
    exact_mod_cast (show maxCount x ≤ N from Finset.sup_le fun i _ ↦ hx i)
  have hu : upper x < (N : ℝ) + 1 := max_lt (hmax.trans_lt hNr) (by linarith)
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  rw [increment, profile_expanded x hn hμ hx, profile_expanded x hn
    (by push_cast; linarith) (fun i ↦ (hx i).trans (Nat.le_succ _)),
    transform_eq_formula x hu, differenceFormula]
  push_cast
  have hs : (∑ i, ∑ j ∈ range (x i), log ((N : ℝ) + 1 - j)) -
      (∑ i, ∑ j ∈ range (x i), log ((N : ℝ) - j)) =
      ∑ i, (log ((N : ℝ) + 1) - log ((N : ℝ) + 1 - (x i : ℝ))) := by
    rw [← sum_sub_distrib]
    exact sum_congr rfl fun i _ ↦ sum_adjacent _ (by exact_mod_cast hx i)
  have hm := mul_div_cancel₀ (∑ i, (log ((N : ℝ) + 1) - log ((N : ℝ) + 1 - (x i : ℝ)))) hn'
  linear_combination hs - hm

end
end UnivariateML.BP2
