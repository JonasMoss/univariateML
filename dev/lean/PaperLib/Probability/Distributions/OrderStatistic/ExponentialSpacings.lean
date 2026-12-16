/-
Copyright (c) 2026 The PaperLib contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public import Mathlib.Probability.Distributions.Exponential
public import Mathlib.Probability.IdentDistrib
public import TauCeti.Data.Fin.Tuple.OrderStatistic

import Mathlib.LinearAlgebra.Matrix.Block
import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
import Mathlib.MeasureTheory.Measure.Lebesgue.EqHaar
import TauCeti.MeasureTheory.Measure.PiWithDensity
import TauCeti.MeasureTheory.Measure.WithDensity
import TauCeti.Probability.Distributions.Exponential.Basic
import TauCeti.Probability.Distributions.OrderStatistic.Joint

/-!
# Rényi's Representation of Exponential Order Statistics via Spacings

This module formalizes Rényi's (1953) joint distributional representation of the order statistics
of an i.i.d. exponential sample `E_0, …, E_{n - 1} ∼ Exp(r)` (`r > 0`) as cumulative sums of
harmonically rescaled exponential spacings `X_{(k)} = ∑_{j = 0}^k E_j / (n - j)` for `0 ≤ k < n`.

The proof combines `TauCeti.Probability.map_orderStatistics_pi` with the triangular linear
bijection `expSpacingVector n`, which has determinant `(n!)⁻¹`, sends `(0, ∞)^n` onto the strictly
increasing positive chamber `{y ∈ ℝ^n : 0 < y_0 < … < y_{n - 1}}`, and preserves coordinate sums.
Inverting `expSpacingVector n` shows that the normalized spacings `(n - k) (X_{(k)} - X_{(k - 1)})`
(with `X_{(-1)} := 0`) are mutually independent `Exp(r)` random variables.

## Main definitions

* `ProbabilityTheory.expSpacingVector`: cumulative harmonic spacing transform
  `k ↦ ∑_{j ≤ k} x_j / (n - j)` on `Fin n → ℝ`.
* `ProbabilityTheory.normalizedSpacings`: inverse normalized spacing transform
  `k ↦ (n - k) * (y_k - y_{k - 1})` (with `y_{-1} := 0`) on `Fin n → ℝ`.
* `ProbabilityTheory.expSpacingLinearMap` and `ProbabilityTheory.expSpacingLinearEquiv`: the
  linear automorphism of `Fin n → ℝ` induced by `expSpacingVector n` with inverse
  `normalizedSpacings n`.

## Main results

* `ProbabilityTheory.map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector`: under
  `Measure.pi (fun _ : Fin n ↦ expMeasure r)`, the sorted order-statistic vector
  `x ↦ (k ↦ TauCeti.orderStatistic k x)` has the same pushforward law as `expSpacingVector n`.
* `ProbabilityTheory.identDistrib_orderStatistic_expSpacingVector`: random-variable form for
  mutually independent `expMeasure r` variables `E : Fin n → Ω → ℝ`.
* `ProbabilityTheory.map_normalizedSpacings_orderStatistic_pi_expMeasure`,
  `ProbabilityTheory.hasLaw_normalizedSpacings_orderStatistic`, and
  `ProbabilityTheory.iIndepFun_normalizedSpacings_orderStatistic`: normalized spacings of i.i.d.
  exponential order statistics are i.i.d. `expMeasure r`.
* `ProbabilityTheory.expSpacingVector_one`, `ProbabilityTheory.expSpacingVector_two_zero`,
  `ProbabilityTheory.expSpacingVector_two_one`, and
  `ProbabilityTheory.map_orderStatistic_last_pi_expMeasure`: `n = 1`, `n = 2`, and maximum
  marginal specializations.
-/

public section

noncomputable section

open MeasureTheory Real Set Finset
open scoped ENNReal

namespace ProbabilityTheory

/-! ### Cumulative harmonic spacing transform and normalized spacings -/

/-- Cumulative harmonic spacing transform `k ↦ ∑_{j ≤ k} x_j / (n - j)` on `Fin n → ℝ`. -/
def expSpacingVector (n : ℕ) (x : Fin n → ℝ) : Fin n → ℝ :=
  fun k : Fin n ↦ ∑ j ∈ Finset.Iic k, x j / ((n - (j : ℕ) : ℕ) : ℝ)

/-- Defining formula for `expSpacingVector`. -/
theorem expSpacingVector_def (n : ℕ) (x : Fin n → ℝ) :
    expSpacingVector n x = fun k : Fin n ↦ ∑ j ∈ Finset.Iic k, x j / ((n - (j : ℕ) : ℕ) : ℝ) := by
  delta expSpacingVector; rfl

/-- Coordinate evaluation of `expSpacingVector`. -/
@[simp]
theorem expSpacingVector_apply (n : ℕ) (x : Fin n → ℝ) (k : Fin n) :
    expSpacingVector n x k = ∑ j ∈ Finset.Iic k, x j / ((n - (j : ℕ) : ℕ) : ℝ) := by
  delta expSpacingVector; rfl

/-- Initial coordinate `k = 0` of `expSpacingVector (n + 1)`. -/
theorem expSpacingVector_zero (n : ℕ) (x : Fin (n + 1) → ℝ) :
    expSpacingVector (n + 1) x 0 = x 0 / ((n + 1 : ℕ) : ℝ) := by
  have h0 : Finset.Iic (0 : Fin (n + 1)) = {0} := by ext j; simp
  rw [expSpacingVector_apply, h0, Finset.sum_singleton]; simp

/-- Recurrence step `k.castSucc ↦ k.succ` for `expSpacingVector (n + 1)`. -/
theorem expSpacingVector_succ (n : ℕ) (x : Fin (n + 1) → ℝ) (k : Fin n) :
    expSpacingVector (n + 1) x k.succ =
      expSpacingVector (n + 1) x k.castSucc + x k.succ / ((n - (k : ℕ) : ℕ) : ℝ) := by
  have hIic : Finset.Iic k.succ = insert k.succ (Finset.Iic k.castSucc) := by
    ext j
    simp only [Finset.mem_Iic, Finset.mem_insert, Fin.le_iff_val_le_val, Fin.ext_iff,
      Fin.val_succ, Fin.val_castSucc]
    omega
  have hnotmem : k.succ ∉ Finset.Iic k.castSucc := by simp [Fin.le_iff_val_le_val]
  rw [expSpacingVector_apply, expSpacingVector_apply, hIic, Finset.sum_insert hnotmem, add_comm]
  simp [Nat.succ_sub_succ]

/-- Normalized spacings `k ↦ (n - k) * (y_k - y_{k - 1})` (with `y_{-1} := 0`) on `Fin n → ℝ`. -/
def normalizedSpacings (n : ℕ) (y : Fin n → ℝ) : Fin n → ℝ :=
  fun k : Fin n ↦ ((n - (k : ℕ) : ℕ) : ℝ) *
    ((Fin.cons 0 y : Fin (n + 1) → ℝ) k.succ - (Fin.cons 0 y : Fin (n + 1) → ℝ) k.castSucc)

/-- Defining formula for `normalizedSpacings`. -/
theorem normalizedSpacings_def (n : ℕ) (y : Fin n → ℝ) :
    normalizedSpacings n y = fun k : Fin n ↦ ((n - (k : ℕ) : ℕ) : ℝ) *
      ((Fin.cons 0 y : Fin (n + 1) → ℝ) k.succ -
        (Fin.cons 0 y : Fin (n + 1) → ℝ) k.castSucc) := by
  delta normalizedSpacings; rfl

/-- Coordinate evaluation of `normalizedSpacings`. -/
@[simp]
theorem normalizedSpacings_apply (n : ℕ) (y : Fin n → ℝ) (k : Fin n) :
    normalizedSpacings n y k = ((n - (k : ℕ) : ℕ) : ℝ) *
      ((Fin.cons 0 y : Fin (n + 1) → ℝ) k.succ -
        (Fin.cons 0 y : Fin (n + 1) → ℝ) k.castSucc) := by
  delta normalizedSpacings; rfl

/-- Initial normalized spacing `k = 0` on `Fin (n + 1) → ℝ`. -/
theorem normalizedSpacings_zero (n : ℕ) (y : Fin (n + 1) → ℝ) :
    normalizedSpacings (n + 1) y 0 = ((n + 1 : ℕ) : ℝ) * y 0 := by simp

/-- Successive normalized spacing `k.succ` on `Fin (n + 1) → ℝ`. -/
theorem normalizedSpacings_castSucc_succ (n : ℕ) (y : Fin (n + 1) → ℝ) (k : Fin n) :
    normalizedSpacings (n + 1) y k.succ =
      ((n - (k : ℕ) : ℕ) : ℝ) * (y k.succ - y k.castSucc) := by
  simp only [normalizedSpacings_apply, Fin.cons_succ]
  rw [Fin.castSucc_succ, Fin.cons_succ]; simp [Nat.succ_sub_succ]

private lemma sub_mul_pos (n : ℕ) (k : Fin n) : (0 : ℝ) < ((n - (k : ℕ) : ℕ) : ℝ) :=
  Nat.cast_pos.mpr (Nat.sub_pos_of_lt k.isLt)

private lemma sub_mul_ne_zero (n : ℕ) (k : Fin n) : ((n - (k : ℕ) : ℕ) : ℝ) ≠ 0 :=
  (sub_mul_pos n k).ne'

/-- `normalizedSpacings n` is a left inverse to `expSpacingVector n`. -/
@[simp]
theorem normalizedSpacings_expSpacingVector (n : ℕ) (x : Fin n → ℝ) :
    normalizedSpacings n (expSpacingVector n x) = x := by
  ext k; cases n with
  | zero => exact Fin.elim0 k
  | succ m =>
    induction k using Fin.cases with
    | zero =>
      rw [normalizedSpacings_zero, expSpacingVector_zero,
        mul_div_cancel₀ _ (Nat.cast_ne_zero.mpr (Nat.succ_ne_zero m))]
    | succ k =>
      rw [normalizedSpacings_castSucc_succ, expSpacingVector_succ, add_sub_cancel_left,
        mul_div_cancel₀ _ (sub_mul_ne_zero m k)]

/-- `expSpacingVector n` is a left inverse to `normalizedSpacings n`. -/
@[simp]
theorem expSpacingVector_normalizedSpacings (n : ℕ) (y : Fin n → ℝ) :
    expSpacingVector n (normalizedSpacings n y) = y := by
  ext k; cases n with
  | zero => exact Fin.elim0 k
  | succ m =>
    induction k using Fin.induction with
    | zero =>
      rw [expSpacingVector_zero, normalizedSpacings_zero,
        mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr (Nat.succ_ne_zero m))]
    | succ k ih =>
      rw [expSpacingVector_succ, ih, normalizedSpacings_castSucc_succ,
        mul_div_cancel_left₀ _ (sub_mul_ne_zero m k), add_sub_cancel]

/-! ### Linear-algebraic structure and Jacobian determinant -/

/-- `expSpacingVector n` bundled as an `ℝ`-linear map on `Fin n → ℝ`. -/
def expSpacingLinearMap (n : ℕ) : (Fin n → ℝ) →ₗ[ℝ] (Fin n → ℝ) where
  toFun := expSpacingVector n
  map_add' x y := by ext k; simp [add_div, Finset.sum_add_distrib]
  map_smul' c x := by ext k; simp [mul_div_assoc, Finset.mul_sum]

/-- Evaluation of `expSpacingLinearMap`. -/
@[simp]
theorem expSpacingLinearMap_apply (n : ℕ) (x : Fin n → ℝ) :
    expSpacingLinearMap n x = expSpacingVector n x := by delta expSpacingLinearMap; rfl

private def normalizedSpacingsLinearMap (n : ℕ) : (Fin n → ℝ) →ₗ[ℝ] (Fin n → ℝ) where
  toFun := normalizedSpacings n
  map_add' x y := by
    ext k; cases n with
    | zero => exact Fin.elim0 k
    | succ m =>
      induction k using Fin.cases with
      | zero => simp [mul_add]
      | succ k => simp only [Pi.add_apply, normalizedSpacings_castSucc_succ]; ring
  map_smul' c x := by
    ext k; cases n with
    | zero => exact Fin.elim0 k
    | succ m =>
      induction k using Fin.cases with
      | zero => simp [mul_left_comm]
      | succ k =>
        simp only [Pi.smul_apply, smul_eq_mul, RingHom.id_apply, normalizedSpacings_castSucc_succ]
        ring

private lemma prod_sub_val_eq_factorial (n : ℕ) :
    ∏ j : Fin n, ((n - (j : ℕ) : ℕ) : ℝ) = (n.factorial : ℝ) := by
  induction n with
  | zero => simp
  | succ m ih =>
    rw [Fin.prod_univ_succ, Nat.factorial_succ, Nat.cast_mul]
    simp only [Fin.val_zero, Nat.sub_zero, Fin.val_succ, Nat.succ_sub_succ, ih]

/-- The determinant of the linear map `expSpacingLinearMap n` is `(n!)⁻¹`. -/
theorem det_expSpacingLinearMap (n : ℕ) :
    LinearMap.det (expSpacingLinearMap n) = (n.factorial : ℝ)⁻¹ := by
  classical
  have hmat : LinearMap.toMatrix' (expSpacingLinearMap n) =
      Matrix.of fun i j : Fin n ↦ if j ≤ i then ((n - (j : ℕ) : ℕ) : ℝ)⁻¹ else 0 := by
    ext i j
    simp only [LinearMap.toMatrix'_apply, expSpacingLinearMap_apply, expSpacingVector_apply,
      Matrix.of_apply, Pi.single_apply]
    by_cases hij : j ≤ i
    · rw [Finset.sum_eq_single j]
      · simp [hij, div_eq_mul_inv]
      · intro b _ hbj; simp [hbj]
      · intro hj; exact absurd (Finset.mem_Iic.mpr hij) hj
    · rw [Finset.sum_eq_zero]
      · simp [hij]
      · intro b hb; simp [show b ≠ j from fun h ↦ hij (h ▸ Finset.mem_Iic.mp hb)]
  have htri : (Matrix.of fun i j : Fin n ↦
      if j ≤ i then ((n - (j : ℕ) : ℕ) : ℝ)⁻¹ else 0).IsLowerTriangular :=
    fun _ _ hij ↦ ite_eq_right (not_le.mpr hij)
  rw [← LinearMap.det_toMatrix', hmat, Matrix.det_of_isLowerTriangular _ htri]
  simp only [Matrix.of_apply, le_refl, ↓reduceIte, Finset.prod_inv_distrib,
    prod_sub_val_eq_factorial]

/-- The linear automorphism of `Fin n → ℝ` given forward by `expSpacingVector n` and backward by
`normalizedSpacings n`. -/
def expSpacingLinearEquiv (n : ℕ) : (Fin n → ℝ) ≃ₗ[ℝ] (Fin n → ℝ) :=
  LinearEquiv.ofLinearMap (expSpacingLinearMap n) (normalizedSpacingsLinearMap n)
    (LinearMap.ext fun y ↦ expSpacingVector_normalizedSpacings n y)
    (LinearMap.ext fun x ↦ normalizedSpacings_expSpacingVector n x)

/-- Forward evaluation of `expSpacingLinearEquiv`. -/
@[simp]
theorem expSpacingLinearEquiv_apply (n : ℕ) (x : Fin n → ℝ) :
    expSpacingLinearEquiv n x = expSpacingVector n x := by simp [expSpacingLinearEquiv]

/-- Inverse evaluation of `expSpacingLinearEquiv`. -/
@[simp]
theorem expSpacingLinearEquiv_symm_apply (n : ℕ) (y : Fin n → ℝ) :
    (expSpacingLinearEquiv n).symm y = normalizedSpacings n y := by
  simp [expSpacingLinearEquiv, normalizedSpacingsLinearMap]

/-! ### Sum preservation and chamber correspondence -/

/-- The coordinate sum of `expSpacingVector n x` equals the coordinate sum of `x`. -/
theorem sum_expSpacingVector (n : ℕ) (x : Fin n → ℝ) :
    ∑ k : Fin n, expSpacingVector n x k = ∑ j : Fin n, x j := by
  simp only [expSpacingVector_apply]
  have hswap : ∑ k : Fin n, ∑ j ∈ Finset.Iic k, x j / ((n - (j : ℕ) : ℕ) : ℝ) =
      ∑ j : Fin n, ∑ _k ∈ Finset.Ici j, x j / ((n - (j : ℕ) : ℕ) : ℝ) := by
    calc
      ∑ k : Fin n, ∑ j ∈ Finset.Iic k, x j / ((n - (j : ℕ) : ℕ) : ℝ)
          = ∑ k : Fin n, ∑ j : Fin n, if j ≤ k then x j / ((n - (j : ℕ) : ℕ) : ℝ) else 0 :=
            Finset.sum_congr rfl fun k _ ↦ by rw [← Finset.sum_filter]; congr 1; ext; simp
      _ = ∑ j : Fin n, ∑ k : Fin n, if j ≤ k then x j / ((n - (j : ℕ) : ℕ) : ℝ) else 0 :=
            Finset.sum_comm
      _ = ∑ j : Fin n, ∑ _k ∈ Finset.Ici j, x j / ((n - (j : ℕ) : ℕ) : ℝ) :=
            Finset.sum_congr rfl fun j _ ↦ by rw [← Finset.sum_filter]; congr 1; ext; simp
  rw [hswap]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  have hinj : Function.Injective (Fin.val : Fin n → ℕ) := fun _ _ h ↦ Fin.ext h
  have hcard : (Finset.Ici j).card = n - (j : ℕ) := by
    have hmap : (Finset.Ici j).map ⟨Fin.val, hinj⟩ = Finset.Ico (j : ℕ) n := by
      ext m
      simp only [Finset.mem_map, Finset.mem_Ici, Function.Embedding.coeFn_mk, Finset.mem_Ico,
        Fin.le_iff_val_le_val]
      exact ⟨fun ⟨k, hjk, hkm⟩ ↦ hkm ▸ ⟨hjk, k.isLt⟩, fun ⟨hjm, hmn⟩ ↦ ⟨⟨m, hmn⟩, hjm, rfl⟩⟩
    rw [← Finset.card_map ⟨Fin.val, hinj⟩, hmap, Nat.card_Ico]
  rw [Finset.sum_const, hcard, nsmul_eq_mul, mul_div_cancel₀ _ (sub_mul_ne_zero n j)]

/-- The coordinate sum of `normalizedSpacings n y` equals the coordinate sum of `y`. -/
theorem sum_normalizedSpacings (n : ℕ) (y : Fin n → ℝ) :
    ∑ k : Fin n, normalizedSpacings n y k = ∑ j : Fin n, y j := by
  have h := sum_expSpacingVector n (normalizedSpacings n y)
  rw [expSpacingVector_normalizedSpacings] at h; exact h.symm

/-- `normalizedSpacings n y` has strictly positive coordinates if and only if `y` is strictly
increasing with strictly positive entries. -/
theorem normalizedSpacings_pos_iff (n : ℕ) (y : Fin n → ℝ) :
    (∀ k : Fin n, 0 < normalizedSpacings n y k) ↔ StrictMono y ∧ ∀ k : Fin n, 0 < y k := by
  cases n with
  | zero => simp [StrictMono]
  | succ m =>
    have hcons : StrictMono (Fin.cons 0 y : Fin (m + 2) → ℝ) ↔ StrictMono y ∧ ∀ k, 0 < y k := by
      rw [Fin.strictMono_cons]
      exact ⟨fun ⟨h0, hy⟩ ↦ ⟨hy, fun k ↦ by simpa using h0 k⟩,
        fun ⟨hy, h0⟩ ↦ ⟨fun k ↦ by simpa using h0 k, hy⟩⟩
    rw [← hcons, Fin.strictMono_iff_lt_succ]
    refine forall_congr' fun k ↦ ?_
    rw [normalizedSpacings_apply, mul_pos_iff_of_pos_left (sub_mul_pos (m + 1) k), sub_pos]

private lemma normalizedSpacings_nonneg_iff (n : ℕ) (y : Fin n → ℝ) :
    (∀ k : Fin n, 0 ≤ normalizedSpacings n y k) ↔ Monotone y ∧ ∀ k : Fin n, 0 ≤ y k := by
  cases n with
  | zero => simp [Monotone]
  | succ m =>
    have hcons : Monotone (Fin.cons 0 y : Fin (m + 2) → ℝ) ↔ Monotone y ∧ ∀ k, 0 ≤ y k := by
      refine ⟨fun hm ↦ ⟨fun _ _ hij ↦ by simpa using hm (Fin.succ_le_succ_iff.mpr hij),
        fun k ↦ by simpa using hm (Fin.zero_le k.succ)⟩, fun ⟨hy, h0⟩ i j hij ↦ ?_⟩
      induction i using Fin.cases with
      | zero =>
        induction j using Fin.cases with
        | zero => simp
        | succ j => simpa using h0 j
      | succ i =>
        induction j using Fin.cases with
        | zero => exact absurd hij (by simp)
        | succ j => simpa using hy (Fin.succ_le_succ_iff.mp hij)
    rw [← hcons, Fin.monotone_iff_le_succ]
    refine forall_congr' fun k ↦ ?_
    rw [normalizedSpacings_apply, mul_nonneg_iff_of_pos_left (sub_mul_pos (m + 1) k), sub_nonneg]

/-- `expSpacingVector n x` is strictly increasing with strictly positive entries if and only if
every coordinate of `x` is strictly positive. -/
theorem expSpacingVector_strictMono_and_pos_iff (n : ℕ) (x : Fin n → ℝ) :
    (StrictMono (expSpacingVector n x) ∧ ∀ k : Fin n, 0 < expSpacingVector n x k) ↔
      ∀ j : Fin n, 0 < x j := by
  rw [← normalizedSpacings_pos_iff, normalizedSpacings_expSpacingVector]

/-! ### Measure-level and random-variable Rényi representations -/

private lemma pi_zero_eq_zero (m : ℕ) :
    Measure.pi (fun _ : Fin (m + 1) ↦ (0 : Measure ℝ)) = 0 := by
  refine Measure.pi_eq (μ := fun _ : Fin (m + 1) ↦ (0 : Measure ℝ)) (μ' := 0) fun s _ ↦ ?_
  simp [Finset.prod_eq_zero (Finset.mem_univ (0 : Fin (m + 1)))]

private lemma restrict_strictMono_and_pos_eq {n : ℕ} {r : ℝ} :
    (Measure.pi fun _ : Fin n ↦ expMeasure r).restrict
        {y : Fin n → ℝ | StrictMono y ∧ ∀ i, 0 < y i} =
      (Measure.pi fun _ : Fin n ↦ expMeasure r).restrict {y : Fin n → ℝ | StrictMono y} := by
  by_cases hr : 0 < r
  · let _ : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
    refine Measure.restrict_congr_set ?_
    have hpos : ∀ᵐ y ∂(Measure.pi fun _ : Fin n ↦ expMeasure r), ∀ i : Fin n, 0 < y i :=
      ae_all_iff.mpr fun i ↦ (MeasureTheory.measurePreserving_eval
        (fun _ : Fin n ↦ expMeasure r) i).quasiMeasurePreserving.ae
        (TauCeti.Probability.ae_pos_expMeasure r)
    filter_upwards [hpos] with y hy; simp [hy]
  · push Not at hr
    cases n with
    | zero =>
      have heq : {y : Fin 0 → ℝ | StrictMono y ∧ ∀ i, 0 < y i} =
          {y : Fin 0 → ℝ | StrictMono y} := by ext; simp
      rw [heq]
    | succ m =>
      have hzero : (Measure.pi fun _ : Fin (m + 1) ↦ expMeasure r) = 0 := by
        rw [expMeasure_of_nonpos hr]; exact pi_zero_eq_zero m
      simp [hzero]

private lemma volume_ae_not_ties (n : ℕ) :
    ∀ᵐ y ∂(volume : Measure (Fin n → ℝ)), ∀ i j : Fin n, i ≠ j → y i ≠ y j := by
  classical
  refine ae_all_iff.mpr fun i ↦ ae_all_iff.mpr fun j ↦ ?_
  by_cases hij : i = j
  · exact Filter.Eventually.of_forall fun _ h ↦ (h hij).elim
  · let S : Submodule ℝ (Fin n → ℝ) :=
      { carrier := {y | y i = y j}
        add_mem' := fun ha hb ↦ by
          simp only [Set.mem_ofPred_eq, Pi.add_apply] at ha hb ⊢; rw [ha, hb]
        zero_mem' := by simp
        smul_mem' := fun _ _ ha ↦ by
          simp only [Set.mem_ofPred_eq, Pi.smul_apply, smul_eq_mul] at ha ⊢; rw [ha] }
    have hne : S ≠ ⊤ := fun htop ↦ by
      have hmem : Pi.single i (1 : ℝ) ∈ S := htop ▸ trivial
      simp [S, Ne.symm hij] at hmem
    have hset : {y : Fin n → ℝ | ¬ (i ≠ j → y i ≠ y j)} = (S : Set (Fin n → ℝ)) := by
      ext y; simp [S, hij]
    rw [ae_iff, hset]
    exact Measure.addHaar_submodule volume S hne

private lemma volume_ae_ne_zero (n : ℕ) :
    ∀ᵐ y ∂(volume : Measure (Fin n → ℝ)), ∀ i : Fin n, y i ≠ 0 := by
  classical
  refine ae_all_iff.mpr fun i ↦ ?_
  let S : Submodule ℝ (Fin n → ℝ) :=
    { carrier := {y | y i = 0}
      add_mem' := fun ha hb ↦ by
        simp only [Set.mem_ofPred_eq, Pi.add_apply] at ha hb ⊢; rw [ha, hb, add_zero]
      zero_mem' := by simp
      smul_mem' := fun _ _ ha ↦ by
        simp only [Set.mem_ofPred_eq, Pi.smul_apply, smul_eq_mul] at ha ⊢; rw [ha, mul_zero] }
  have hne : S ≠ ⊤ := fun htop ↦ by
    have hmem : Pi.single i (1 : ℝ) ∈ S := htop ▸ trivial
    simp [S] at hmem
  have hset : {y : Fin n → ℝ | ¬ y i ≠ 0} = (S : Set (Fin n → ℝ)) := by ext y; simp [S]
  rw [ae_iff, hset]
  exact Measure.addHaar_submodule volume S hne

private lemma prod_exponentialPDF_normalizedSpacings_ae_eq {n : ℕ} {r : ℝ} (hr : 0 < r) :
    (fun y : Fin n → ℝ ↦ ∏ i : Fin n, exponentialPDF r (normalizedSpacings n y i)) =ᵐ[volume]
      ({y : Fin n → ℝ | StrictMono y ∧ ∀ i, 0 < y i}.indicator
        fun y ↦ ∏ i : Fin n, exponentialPDF r (y i)) := by
  filter_upwards [volume_ae_not_ties n, volume_ae_ne_zero n] with y hties hne0
  by_cases hy : StrictMono y ∧ ∀ i, 0 < y i
  · rw [Set.indicator_of_mem hy]
    have hsp : ∀ i, 0 < normalizedSpacings n y i := (normalizedSpacings_pos_iff n y).mpr hy
    have hprod (z : Fin n → ℝ) (hz : ∀ i, 0 < z i) :
        ∏ i : Fin n, exponentialPDF r (z i) =
          ENNReal.ofReal (r ^ n * Real.exp (-r * ∑ i : Fin n, z i)) := by
      simp_rw [exponentialPDF_of_nonneg (hz _).le, ← neg_mul]
      rw [← ENNReal.ofReal_prod_of_nonneg (fun _ _ ↦ mul_nonneg hr.le (Real.exp_nonneg _)),
        Finset.prod_mul_distrib, Finset.prod_const, Finset.card_univ, Fintype.card_fin,
        ← Real.exp_sum, ← Finset.mul_sum]
    rw [hprod _ hsp, hprod _ hy.2, sum_normalizedSpacings]
  · rw [Set.indicator_of_notMem hy]
    have hnotall : ¬ ∀ i, 0 ≤ normalizedSpacings n y i := fun hnonneg ↦ by
      obtain ⟨hmono, hpos0⟩ := (normalizedSpacings_nonneg_iff n y).mp hnonneg
      exact hy ⟨hmono.strictMono_of_injective (Function.injective_iff_pairwise_ne.mpr hties),
        fun i ↦ lt_of_le_of_ne (hpos0 i) (hne0 i).symm⟩
    push Not at hnotall
    obtain ⟨i, hi⟩ := hnotall
    exact Finset.prod_eq_zero (Finset.mem_univ i) (exponentialPDF_of_neg hi)

private lemma map_expSpacingVector_pi_expMeasure {n : ℕ} {r : ℝ} (hr : 0 < r) :
    (Measure.pi fun _ : Fin n ↦ expMeasure r).map (expSpacingVector n) =
      n.factorial • (Measure.pi fun _ : Fin n ↦ expMeasure r).restrict
        {y : Fin n → ℝ | StrictMono y ∧ ∀ i, 0 < y i} := by
  let _ : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
  have hpi_dens : (Measure.pi fun _ : Fin n ↦ expMeasure r) =
      (volume : Measure (Fin n → ℝ)).withDensity
        (fun x ↦ ∏ i : Fin n, exponentialPDF r (x i)) := by
    have h1 : (fun _ : Fin n ↦ expMeasure r) =
        fun _ : Fin n ↦ (volume : Measure ℝ).withDensity (exponentialPDF r) :=
      funext fun _ ↦ TauCeti.Probability.expMeasure_eq_withDensity r
    have hsig : SigmaFinite ((volume : Measure ℝ).withDensity (exponentialPDF r)) := by
      rw [← TauCeti.Probability.expMeasure_eq_withDensity]; infer_instance
    rw [h1]
    exact @TauCeti.pi_withDensity (Fin n) _ (fun _ ↦ ℝ) _
      (fun _ : Fin n ↦ (volume : Measure ℝ)) _ (fun _ ↦ exponentialPDF r)
      (fun _ ↦ (measurable_exponentialPDFReal r).ennreal_ofReal) (fun _ ↦ hsig)
  let e : (Fin n → ℝ) ≃ᵐ (Fin n → ℝ) :=
    (expSpacingLinearEquiv n).toContinuousLinearEquiv.toHomeomorph.toMeasurableEquiv
  have he : (e : (Fin n → ℝ) → (Fin n → ℝ)) = expSpacingVector n := funext fun x ↦ by simp [e]
  have he_symm : (e.symm : (Fin n → ℝ) → (Fin n → ℝ)) = normalizedSpacings n :=
    funext fun y ↦ by simp [e]
  have hdet : LinearMap.det (expSpacingLinearMap n) ≠ 0 := by
    rw [det_expSpacingLinearMap]
    exact inv_ne_zero (Nat.cast_ne_zero.mpr (Nat.factorial_ne_zero n))
  have hvol : (volume : Measure (Fin n → ℝ)).map e = (n.factorial : ℝ≥0∞) • volume := by
    have hlin : (e : (Fin n → ℝ) → (Fin n → ℝ)) = expSpacingLinearMap n := he
    rw [hlin, Real.map_linearMap_volume_pi_eq_smul_volume_pi hdet, det_expSpacingLinearMap,
      inv_inv, abs_of_pos (Nat.cast_pos.mpr (Nat.factorial_pos n)), ENNReal.ofReal_natCast]
  have hmeas_set : MeasurableSet {y : Fin n → ℝ | StrictMono y ∧ ∀ i, 0 < y i} := by
    simp only [Set.ofPred_and, Set.ofPred_forall]
    exact TauCeti.measurableSet_setOf_strictMono.inter
      (MeasurableSet.iInter fun i ↦ measurable_pi_apply i measurableSet_Ioi)
  calc
    (Measure.pi fun _ : Fin n ↦ expMeasure r).map (expSpacingVector n)
        = ((volume : Measure (Fin n → ℝ)).withDensity
            (fun x ↦ ∏ i : Fin n, exponentialPDF r (x i))).map e := by rw [hpi_dens, he]
    _ = ((volume : Measure (Fin n → ℝ)).map e).withDensity
          (fun y ↦ ∏ i : Fin n, exponentialPDF r (normalizedSpacings n y i)) := by
          rw [MeasurableEquiv.map_withDensity, he_symm]
    _ = (n.factorial : ℝ≥0∞) • (volume : Measure (Fin n → ℝ)).withDensity
          ({y : Fin n → ℝ | StrictMono y ∧ ∀ i, 0 < y i}.indicator
            fun y ↦ ∏ i : Fin n, exponentialPDF r (y i)) := by
          rw [hvol, withDensity_smul_measure,
            withDensity_congr_ae (prod_exponentialPDF_normalizedSpacings_ae_eq hr)]
    _ = n.factorial • (Measure.pi fun _ : Fin n ↦ expMeasure r).restrict
          {y : Fin n → ℝ | StrictMono y ∧ ∀ i, 0 < y i} := by
          rw [withDensity_indicator hmeas_set, ← restrict_withDensity hmeas_set,
            Nat.cast_smul_eq_nsmul, hpi_dens]

/-- **Measure-level Rényi spacing representation.** For every `n : ℕ` and `r : ℝ`, the sorted
order statistics of `n` independent `expMeasure r` coordinates have the exact same joint law as
`expSpacingVector n`. -/
theorem map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector (n : ℕ) (r : ℝ) :
    (Measure.pi fun _ : Fin n ↦ expMeasure r).map (fun x k ↦ TauCeti.orderStatistic k x) =
      (Measure.pi fun _ : Fin n ↦ expMeasure r).map (expSpacingVector n) := by
  by_cases hr : 0 < r
  · let _ : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
    rw [TauCeti.Probability.map_orderStatistics_pi, map_expSpacingVector_pi_expMeasure hr,
      restrict_strictMono_and_pos_eq]
  · push Not at hr
    cases n with
    | zero => congr 1; funext x k; exact Fin.elim0 k
    | succ m =>
      have hzero : (Measure.pi fun _ : Fin (m + 1) ↦ expMeasure r) = 0 := by
        rw [expMeasure_of_nonpos hr]; exact pi_zero_eq_zero m
      simp [hzero]

/-- **Random-variable Rényi spacing representation.** If `E : Fin n → Ω → ℝ` are mutually
independent random variables with common law `expMeasure r` under `P`, then their order-statistic
vector `(TauCeti.orderStatistic k (fun i ↦ E i ω))_{k : Fin n}` and the cumulative harmonic
spacing vector `expSpacingVector n (fun i ↦ E i ω)` are identically distributed. -/
theorem identDistrib_orderStatistic_expSpacingVector {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {n : ℕ} {r : ℝ} {E : Fin n → Ω → ℝ}
    (hindep : iIndepFun E P) (hlaw : ∀ i : Fin n, HasLaw (E i) (expMeasure r) P) :
    IdentDistrib
      (fun ω k ↦ TauCeti.orderStatistic k (fun i ↦ E i ω))
      (fun ω ↦ expSpacingVector n (fun i ↦ E i ω)) P P := by
  cases n with
  | zero =>
    have heq : (fun ω (k : Fin 0) ↦ TauCeti.orderStatistic k (fun i ↦ E i ω)) =
        (fun ω ↦ expSpacingVector 0 (fun i ↦ E i ω)) := by
      funext _ k; exact Fin.elim0 k
    rw [heq]; exact IdentDistrib.refl (by fun_prop)
  | succ m =>
    have hr : 0 < r := TauCeti.Probability.pos_of_hasLaw_expMeasure (hlaw 0)
    let _ : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
    have hpi : HasLaw (fun ω i ↦ E i ω) (Measure.pi fun _ : Fin (m + 1) ↦ expMeasure r) P :=
      hindep.hasLaw_pi hlaw
    have hmeas_ord : Measurable (fun x : Fin (m + 1) → ℝ ↦
        fun k ↦ TauCeti.orderStatistic k x) := by fun_prop
    have hmeas_sp : Measurable (expSpacingVector (m + 1)) :=
      (expSpacingLinearEquiv (m + 1)).toContinuousLinearEquiv.continuous.measurable
    have hord_law := (hasLaw_map hmeas_ord.aemeasurable).fun_comp hpi
    have hsp_law := (hasLaw_map hmeas_sp.aemeasurable).fun_comp hpi
    rw [map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector (m + 1) r] at hord_law
    exact hord_law.identDistrib hsp_law

/-! ### Independence and exponentiality of normalized spacings -/

/-- **Normalized spacings of i.i.d. exponential order statistics (measure-level form).**
Applying `normalizedSpacings n` to the sorted order-statistic vector of `n` independent
`expMeasure r` coordinates recovers `Measure.pi (fun _ : Fin n ↦ expMeasure r)`. -/
theorem map_normalizedSpacings_orderStatistic_pi_expMeasure (n : ℕ) (r : ℝ) :
    (Measure.pi fun _ : Fin n ↦ expMeasure r).map
        (fun x ↦ normalizedSpacings n (fun k ↦ TauCeti.orderStatistic k x)) =
      Measure.pi fun _ : Fin n ↦ expMeasure r := by
  have hmeas_ord : Measurable (fun x : Fin n → ℝ ↦ fun k ↦ TauCeti.orderStatistic k x) := by
    fun_prop
  have hmeas_ns : Measurable (normalizedSpacings n) :=
    (expSpacingLinearEquiv n).symm.toContinuousLinearEquiv.continuous.measurable
  have hmeas_sp : Measurable (expSpacingVector n) :=
    (expSpacingLinearEquiv n).toContinuousLinearEquiv.continuous.measurable
  have hcomp1 : (fun x ↦ normalizedSpacings n (fun k ↦ TauCeti.orderStatistic k x)) =
      normalizedSpacings n ∘ (fun x k ↦ TauCeti.orderStatistic k x) := rfl
  have hcomp2 : normalizedSpacings n ∘ expSpacingVector n = id :=
    funext (normalizedSpacings_expSpacingVector n)
  rw [hcomp1, ← Measure.map_map hmeas_ns hmeas_ord,
    map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector n r,
    Measure.map_map hmeas_ns hmeas_sp, hcomp2, Measure.map_id]

/-- **Random-variable joint law of normalized spacings.** For mutually independent `expMeasure r`
variables `E : Fin n → Ω → ℝ`, the normalized spacings
`D_k := (n - k) * (E_{(k)} - E_{(k - 1)})` (`E_{(-1)} := 0`) have joint law
`Measure.pi (fun _ : Fin n ↦ expMeasure r)`. -/
theorem hasLaw_normalizedSpacings_orderStatistic {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {n : ℕ} {r : ℝ} {E : Fin n → Ω → ℝ}
    (hindep : iIndepFun E P) (hlaw : ∀ i : Fin n, HasLaw (E i) (expMeasure r) P) :
    HasLaw (fun ω ↦ normalizedSpacings n (fun k ↦ TauCeti.orderStatistic k (fun i ↦ E i ω)))
      (Measure.pi fun _ : Fin n ↦ expMeasure r) P := by
  cases n with
  | zero =>
    refine ⟨by fun_prop, ?_⟩
    ext s _
    by_cases h0 : (0 : Fin 0 → ℝ) ∈ s
    · have hs : s = Set.univ := Set.ext fun y ↦ by
        simp only [Set.mem_univ, iff_true]; exact Subsingleton.elim y 0 ▸ h0
      simp [hs]
    · have hs : s = ∅ := Set.ext fun y ↦ by
        simp only [Set.mem_empty_iff_false, iff_false]
        exact fun hys ↦ h0 (Subsingleton.elim 0 y ▸ hys)
      simp [hs]
  | succ m =>
    have hr : 0 < r := TauCeti.Probability.pos_of_hasLaw_expMeasure (hlaw 0)
    let _ : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
    have hpi : HasLaw (fun ω i ↦ E i ω) (Measure.pi fun _ : Fin (m + 1) ↦ expMeasure r) P :=
      hindep.hasLaw_pi hlaw
    have hmeas_ord : Measurable (fun x : Fin (m + 1) → ℝ ↦
        fun k ↦ TauCeti.orderStatistic k x) := by fun_prop
    have hmeas_ns : Measurable (normalizedSpacings (m + 1)) :=
      (expSpacingLinearEquiv (m + 1)).symm.toContinuousLinearEquiv.continuous.measurable
    have hmeas_comp : Measurable (fun x : Fin (m + 1) → ℝ ↦
        normalizedSpacings (m + 1) (fun k ↦ TauCeti.orderStatistic k x)) :=
      hmeas_ns.comp hmeas_ord
    have hcomp : (fun ω ↦ normalizedSpacings (m + 1)
          (fun k ↦ TauCeti.orderStatistic k (fun i ↦ E i ω))) =
        (fun x ↦ normalizedSpacings (m + 1) (fun k ↦ TauCeti.orderStatistic k x)) ∘
          (fun ω i ↦ E i ω) := rfl
    rw [hcomp]
    have hlaw_comp := (hasLaw_map hmeas_comp.aemeasurable).comp hpi
    rw [map_normalizedSpacings_orderStatistic_pi_expMeasure (m + 1) r] at hlaw_comp
    exact hlaw_comp

/-- **Mutual independence of normalized spacings.** For mutually independent `expMeasure r`
variables `E : Fin n → Ω → ℝ`, the individual normalized spacings
`k ↦ (ω ↦ normalizedSpacings n (fun j ↦ TauCeti.orderStatistic j (fun i ↦ E i ω)) k)` are
mutually independent under `P`. -/
theorem iIndepFun_normalizedSpacings_orderStatistic {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {n : ℕ} {r : ℝ} {E : Fin n → Ω → ℝ}
    (hindep : iIndepFun E P) (hlaw : ∀ i : Fin n, HasLaw (E i) (expMeasure r) P) :
    iIndepFun
      (fun (k : Fin n) (ω : Ω) ↦
        normalizedSpacings n (fun j ↦ TauCeti.orderStatistic j (fun i ↦ E i ω)) k) P := by
  have hjoint := hasLaw_normalizedSpacings_orderStatistic hindep hlaw
  have hiff := iIndepFun_iff_map_fun_eq_pi_map (μ := P)
    (f := fun (k : Fin n) (ω : Ω) ↦
      normalizedSpacings n (fun j ↦ TauCeti.orderStatistic j (fun i ↦ E i ω)) k)
    (fun k ↦ (measurable_pi_apply k).comp_aemeasurable hjoint.aemeasurable)
  rw [hiff]
  cases n with
  | zero =>
    ext s _
    by_cases h0 : (0 : Fin 0 → ℝ) ∈ s
    · have hs : s = Set.univ := Set.ext fun y ↦ by
        simp only [Set.mem_univ, iff_true]; exact Subsingleton.elim y 0 ▸ h0
      simp [hs]
    · have hs : s = ∅ := Set.ext fun y ↦ by
        simp only [Set.mem_empty_iff_false, iff_false]
        exact fun hys ↦ h0 (Subsingleton.elim 0 y ▸ hys)
      simp [hs]
  | succ m =>
    have hr : 0 < r := TauCeti.Probability.pos_of_hasLaw_expMeasure (hlaw 0)
    let _ : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
    have hmarg : ∀ k : Fin (m + 1),
        P.map (fun ω ↦ normalizedSpacings (m + 1)
          (fun j ↦ TauCeti.orderStatistic j (fun i ↦ E i ω)) k) = expMeasure r := fun k ↦ by
      have heval := MeasureTheory.measurePreserving_eval (fun _ : Fin (m + 1) ↦ expMeasure r) k
      have hcomp : (fun ω ↦ normalizedSpacings (m + 1)
            (fun j ↦ TauCeti.orderStatistic j (fun i ↦ E i ω)) k) =
          Function.eval k ∘ (fun ω ↦ normalizedSpacings (m + 1)
            (fun j ↦ TauCeti.orderStatistic j (fun i ↦ E i ω))) := rfl
      rw [hcomp, ((hasLaw_map (measurable_pi_apply k).aemeasurable).comp hjoint).map_eq,
        heval.map_eq]
    simp_rw [hmarg]; exact hjoint.map_eq

/-! ### Base cases and maximum marginal check -/

/-- For `n = 1`, `expSpacingVector 1` is the identity on `Fin 1 → ℝ`. -/
theorem expSpacingVector_one (x : Fin 1 → ℝ) :
    expSpacingVector 1 x = x := by
  ext k; fin_cases k
  simp

/-- For `n = 2`, the minimum coordinate `k = 0` of `expSpacingVector 2 x` is `x 0 / 2`. -/
theorem expSpacingVector_two_zero (x : Fin 2 → ℝ) :
    expSpacingVector 2 x 0 = x 0 / 2 := by
  simp

/-- For `n = 2`, the maximum coordinate `k = 1` of `expSpacingVector 2 x` is `x 0 / 2 + x 1`. -/
theorem expSpacingVector_two_one (x : Fin 2 → ℝ) :
    expSpacingVector 2 x 1 = x 0 / 2 + x 1 := by
  have h1 := expSpacingVector_succ 1 x 0
  have h0 : expSpacingVector (1 + 1) x (Fin.castSucc 0) = x 0 / 2 := expSpacingVector_two_zero x
  change expSpacingVector (1 + 1) x (Fin.succ 0) = x 0 / 2 + x (Fin.succ 0)
  rw [h1, h0]; norm_num

/-- **Maximum marginal check.** Projecting Rényi's joint spacing representation onto the top
coordinate `Fin.last n` shows that `TauCeti.orderStatistic (Fin.last n)` has the same pushforward
law as `∑ j : Fin (n + 1), x j / ((n + 1 - j : ℕ) : ℝ)`. -/
theorem map_orderStatistic_last_pi_expMeasure (n : ℕ) (r : ℝ) :
    (Measure.pi fun _ : Fin (n + 1) ↦ expMeasure r).map
        (TauCeti.orderStatistic (Fin.last n)) =
      (Measure.pi fun _ : Fin (n + 1) ↦ expMeasure r).map
        (fun x ↦ ∑ j : Fin (n + 1), x j / ((n + 1 - (j : ℕ) : ℕ) : ℝ)) := by
  have heval : Measurable (Function.eval (Fin.last n) : (Fin (n + 1) → ℝ) → ℝ) :=
    measurable_pi_apply (Fin.last n)
  have hord : Measurable (fun x : Fin (n + 1) → ℝ ↦
      fun k ↦ TauCeti.orderStatistic k x) := by fun_prop
  have hsp : Measurable (expSpacingVector (n + 1)) :=
    (expSpacingLinearEquiv (n + 1)).toContinuousLinearEquiv.continuous.measurable
  have hlast_eq : (fun x : Fin (n + 1) → ℝ ↦ expSpacingVector (n + 1) x (Fin.last n)) =
      fun x : Fin (n + 1) → ℝ ↦ ∑ j : Fin (n + 1), x j / ((n + 1 - (j : ℕ) : ℕ) : ℝ) := by
    funext x; rw [expSpacingVector_apply]; congr 1; ext j; simp [Fin.le_last]
  have h1 : (TauCeti.orderStatistic (Fin.last n) : (Fin (n + 1) → ℝ) → ℝ) =
      Function.eval (Fin.last n) ∘ (fun x k ↦ TauCeti.orderStatistic k x) := rfl
  have h2 : (fun x : Fin (n + 1) → ℝ ↦ expSpacingVector (n + 1) x (Fin.last n)) =
      Function.eval (Fin.last n) ∘ expSpacingVector (n + 1) := rfl
  rw [h1, ← hlast_eq, h2, ← Measure.map_map heval hord, ← Measure.map_map heval hsp,
    map_orderStatistic_pi_expMeasure_eq_map_expSpacingVector (n + 1) r]

end ProbabilityTheory
