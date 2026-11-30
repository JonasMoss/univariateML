module

public import UnivariateML.Family.MC2HyperGrid
public import UnivariateML.Family.Base7bHyperBinary
public import UnivariateML.Family.MC2Binomial

import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Data.Rat.Floor
import Mathlib.Data.Finset.Fold
import Mathlib.Analysis.Polynomial.CauchyBound
import Mathlib.Analysis.Polynomial.Order
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-!
# Effective all - free hypergeometric comparison

An explicit two - design envelope bounds the underdispersed scan. At or
above Poisson dispersion, a rational rate bound and the signed quadratic
expansion bound the growing corner. A fixed - design bound completes the
population cutoff. The residue solver certifies each affine tail by evaluating
one compatible representative beyond a bound on all roots.

## Deviations

The population cutoff for the residual underdispersed grid is zero because
the large - design envelope applies uniformly to all populations. The rate
bound on the Poisson branch uses this envelope and one term of the
exponential series.
-/

@[expose] public section

open Finset Real UnivariateML.Hypergeometric
open scoped Topology NNReal

namespace UnivariateML.HX1Hyper

/-! ## Histogram statistics and rational Poisson brackets -/

private def total {h : ℕ} (x : Fin h → ℕ) : ℕ := ∑ i, x i
private def largest {h : ℕ} (x : Fin h → ℕ) : ℕ := univ.sup x
def meanQ {h : ℕ} (x : Fin h → ℕ) : ℚ := ((∑ i, x i : ℕ) : ℚ) / h
def varianceQ {h : ℕ} (x : Fin h → ℕ) : ℚ :=
  (∑ i, ((x i : ℚ) - meanQ x) ^ 2) / h

private theorem mean_cast {h : ℕ} (x : Fin h → ℕ) :
    (meanQ x : ℝ) = BinomialSize.mean x := by
  simp [meanQ, BinomialSize.mean]

private theorem variance_cast {h : ℕ} (x : Fin h → ℕ) :
    (varianceQ x : ℝ) = BinomialSize.variance x := by
  simp [varianceQ, mean_cast, BinomialSize.variance]

private theorem lt_ceil_succ (q : ℚ) : (q : ℝ) < (⌈q⌉₊ + 1 : ℕ) := by
  exact_mod_cast (Nat.le_ceil q).trans_lt (show (⌈q⌉₊ : ℚ) < (↑(⌈q⌉₊ + 1) : ℚ) by
    exact_mod_cast Nat.lt_succ_self ⌈q⌉₊)

private theorem count_le_total {h : ℕ} (x : Fin h → ℕ) (i : Fin h) : x i ≤ total x :=
  single_le_sum (fun _ _ ↦ Nat.zero_le _) (mem_univ i)

private theorem mean_pos {h : ℕ} (hh : 0 < h) {x : Fin h → ℕ} (hx : 0 < total x) :
    0 < BinomialSize.mean x := by
  rw [← mean_cast, meanQ, Rat.cast_div, Rat.cast_natCast, Rat.cast_natCast]
  exact div_pos (by exact_mod_cast hx) (by exact_mod_cast hh)

private theorem mean_mul_size {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    BinomialSize.mean x * h = total x := by
  rw [← mean_cast, meanQ, Rat.cast_div, Rat.cast_natCast, Rat.cast_natCast]
  exact div_mul_cancel₀ _ (Nat.cast_ne_zero.mpr hh.ne')

def faceQ {h : ℕ} (x : Fin h → ℕ) (d : ℕ) : ℚ :=
  ∏ i, (d.choose (x i) : ℚ) * (meanQ x / d) ^ x i * (1 - meanQ x / d) ^ (d - x i)

private theorem face_cast {h : ℕ} (x : Fin h → ℕ) (d : ℕ) :
    (faceQ x d : ℝ) = ∏ i, Discrete4Hyper.binomialFace d (x i) (BinomialSize.mean x / d) := by
  simp [faceQ, mean_cast, Discrete4Hyper.binomialFace]

noncomputable def poisson {h : ℕ} (x : Fin h → ℕ) : ℝ :=
  ∏ i, BinomialSize.mean x ^ x i / (x i).factorial * exp (-BinomialSize.mean x)

private def poissonScale {h : ℕ} (x : Fin h → ℕ) : ℚ :=
  ∏ i, meanQ x ^ x i / (x i).factorial

private theorem poisson_scaled {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    poisson x = (poissonScale x : ℝ) / (exp 1) ^ (total x) := by
  unfold poisson poissonScale
  simp only [prod_mul_distrib, prod_const, card_univ, Fintype.card_fin,
    Rat.cast_prod, Rat.cast_div, Rat.cast_pow, mean_cast, Rat.cast_natCast]
  rw [← exp_nat_mul, ← exp_nat_mul, div_eq_mul_inv, ← exp_neg]
  congr 2
  rw [mul_one, mul_neg, mul_comm (h : ℝ), mean_mul_size hh x]

private theorem poisson_exp {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) (hx : 0 < total x) :
    exp (BinomialSize.poissonLogLik x) = poisson x := by
  unfold BinomialSize.poissonLogLik poisson
  rw [exp_sum]
  apply prod_congr rfl
  intro i _
  rw [exp_sub, exp_sub, exp_nat_mul, exp_log (mean_pos hh hx),
    exp_log (by positivity : 0 < ((x i).factorial : ℝ)), exp_neg, div_eq_mul_inv]

private def expLower (n : ℕ) : ℚ := ∑ j ∈ range (n + 1), (1 : ℚ) / j.factorial
private def expUpper (n : ℕ) : ℚ := expLower n + 2 / (n + 1 : ℕ)

private theorem exp_lower_one (n : ℕ) : 1 ≤ (expLower n : ℝ) := by
  have H : 1 ≤ expLower n := by
    simpa [expLower] using (single_le_sum
      (s := range (n + 1)) (f := fun j ↦ (1 : ℚ) / j.factorial)
      (fun _ _ ↦ by positivity) (mem_range.mpr (Nat.succ_pos n)) : _)
  exact_mod_cast H

private theorem exp_bracket (n : ℕ) : (expLower n : ℝ) ≤ exp 1 ∧ exp 1 ≤ (expUpper n : ℝ) := by
  have hl : (expLower n : ℝ) = ∑ j ∈ range (n + 1), (1 : ℝ) ^ j / j.factorial := by
    simp [expLower]
  constructor
  · rw [hl]
    exact sum_le_exp_of_nonneg zero_le_one _
  · refine (exp_bound' zero_le_one le_rfl (Nat.succ_pos n)).trans ?_
    simp only [expUpper, Rat.cast_add, Rat.cast_div, Rat.cast_ofNat, Rat.cast_natCast, hl,
      one_pow, one_mul]
    apply add_le_add_right
    have hn : (0 : ℝ) < (↑(n + 1 : ℕ) : ℝ) := by positivity
    rw [div_le_div_iff₀ (mul_pos (by positivity) hn) hn]
    have H : (↑(n + 1 : ℕ) : ℝ) ≤ ((n + 1).factorial : ℝ) := by
      exact_mod_cast (n + 1).self_le_factorial
    simp only [Nat.succ_eq_add_one, Nat.cast_add, Nat.cast_one] at H hn ⊢
    nlinarith only [H, hn, mul_le_mul_of_nonneg_right H hn.le]

private def poissonLower {h : ℕ} (x : Fin h → ℕ) (n : ℕ) : ℚ :=
  poissonScale x / (expUpper n) ^ (total x)

private def poissonUpper {h : ℕ} (x : Fin h → ℕ) (n : ℕ) : ℚ :=
  poissonScale x / (expLower n) ^ (total x)

private theorem poisson_bracket {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) (hx : 0 < total x)
    (n : ℕ) :
    0 < (poissonLower x n : ℝ) ∧
    (poissonLower x n : ℝ) ≤ poisson x ∧ poisson x ≤ (poissonUpper x n : ℝ) ∧
    (poissonUpper x n : ℝ) * (1 - 2 * total x / (↑(n + 1 : ℕ) : ℝ)) ≤
      (poissonLower x n : ℝ) := by
  have hlo := exp_lower_one n
  have hhi : (expUpper n : ℝ) = (expLower n : ℝ) + 2 / (↑(n + 1 : ℕ) : ℝ) := by simp [expUpper]
  have he := exp_bracket n
  have hc : 0 < (poissonScale x : ℝ) := by
    simp only [poissonScale, Rat.cast_prod, Rat.cast_div, Rat.cast_pow, mean_cast, Rat.cast_natCast]
    exact prod_pos fun i _ ↦ div_pos (pow_pos (mean_pos hh hx) _) (by positivity)
  have hLpos : 0 < (expLower n : ℝ) := zero_lt_one.trans_le hlo
  have hUpos : 0 < (expUpper n : ℝ) := (exp_pos 1).trans_le he.2
  rw [poisson_scaled hh]
  simp only [poissonLower, poissonUpper, Rat.cast_div, Rat.cast_pow]
  refine ⟨by positivity, ?_, ?_, ?_⟩
  · gcongr
    exact he.2
  · gcongr
    exact he.1
  · have hden : 0 < (↑(n + 1 : ℕ) : ℝ) := by positivity
    have hU : 1 ≤ (expUpper n : ℝ) := by
      rw [hhi]
      linarith [show 0 ≤ 2 / (↑(n + 1 : ℕ) : ℝ) by positivity]
    have hr : 1 - 2 / (↑(n + 1 : ℕ) : ℝ) ≤ (expLower n : ℝ) / (expUpper n : ℝ) := by
      apply (le_div_iff₀ (show 0 < (expUpper n : ℝ) by linarith)).mpr
      rw [sub_mul, one_mul]
      have H := mul_le_mul_of_nonneg_right hU (show 0 ≤ 2 / (↑(n + 1 : ℕ) : ℝ) by positivity)
      rw [one_mul] at H
      linarith only [H, hhi]
    have hp := one_add_mul_sub_le_pow (a := (expLower n : ℝ) / (expUpper n : ℝ))
      ((by norm_num : (-1 : ℝ) ≤ 0).trans (by positivity)) (total x)
    have H : 1 - 2 * (total x : ℝ) / (↑(n + 1 : ℕ) : ℝ) ≤
        ((expLower n : ℝ) / (expUpper n : ℝ)) ^ (total x) := by
      have H := mul_le_mul_of_nonneg_left hr (Nat.cast_nonneg (α := ℝ) (total x))
      rw [mul_sub, mul_one, ← mul_div_assoc, mul_comm (↑(total x) : ℝ) 2] at H
      nlinarith only [hp, H]
    calc
      _ ≤ ((poissonScale x : ℝ) / (expLower n : ℝ) ^ total x) *
          ((expLower n : ℝ) / (expUpper n : ℝ)) ^ total x :=
        mul_le_mul_of_nonneg_left H (by positivity)
      _ = _ := by rw [div_pow]; field_simp

private theorem poisson_upper_separates {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) {b : ℝ} (hb : poisson x < b) (minPrecision : ℕ) :
    ∃ n ≥ minPrecision, (poissonUpper x n : ℝ) < b := by
  have hp : 0 < poisson x := (poisson_bracket hh x hx 0).1.trans_le (poisson_bracket hh x hx 0).2.1
  have hb' := hp.trans hb
  obtain ⟨j, hj⟩ := exists_nat_gt (2 * total x * b / (b - poisson x))
  let n := max j minPrecision
  have hn : 2 * total x * b / (b - poisson x) < (n : ℝ) :=
    hj.trans_le (by exact_mod_cast le_max_left j minPrecision)
  have H : 2 * total x * b / (b - poisson x) < (↑(n + 1 : ℕ) : ℝ) := by
    exact hn.trans_le (by exact_mod_cast Nat.le_succ n)
  have hn' : 0 < (↑(n + 1 : ℕ) : ℝ) := by positivity
  have H' := (div_lt_iff₀ (sub_pos.mpr hb)).mp H
  have hsep : poisson x < b * (1 - 2 * total x / (↑(n + 1 : ℕ) : ℝ)) := by
    rw [mul_sub, mul_one, ← mul_div_assoc, lt_sub_iff_add_lt,
      ← lt_sub_iff_add_lt']
    exact (div_lt_iff₀ hn').mpr (by linarith only [H'])
  have hε : 0 < 1 - 2 * total x / (↑(n + 1 : ℕ) : ℝ) :=
    pos_of_mul_pos_right (hp.trans hsep) hb'.le
  exact ⟨n, le_max_right _ _, (mul_lt_mul_iff_left₀ hε).mp (((poisson_bracket hh x hx n).2.2.2.trans
    (poisson_bracket hh x hx n).2.1).trans_lt hsep)⟩

private theorem poisson_lower_separates {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) {b : ℝ} (hb : b < poisson x) :
    ∃ n, b < (poissonLower x n : ℝ) := by
  have hp : 0 < poisson x := (poisson_bracket hh x hx 0).1.trans_le (poisson_bracket hh x hx 0).2.1
  by_cases hb' : 0 ≤ b
  swap
  · exact ⟨0, (lt_of_not_ge hb').trans (poisson_bracket hh x hx 0).1⟩
  obtain ⟨n, hn⟩ := exists_nat_gt (2 * total x * poisson x / (poisson x - b))
  have H : 2 * total x * poisson x / (poisson x - b) < (↑(n + 1 : ℕ) : ℝ) := by
    exact hn.trans_le (by exact_mod_cast Nat.le_succ n)
  have hn' : 0 < (↑(n + 1 : ℕ) : ℝ) := by positivity
  have H' := (div_lt_iff₀ (sub_pos.mpr hb)).mp H
  have hsep : b < poisson x * (1 - 2 * total x / (↑(n + 1 : ℕ) : ℝ)) := by
    rw [mul_sub, mul_one, ← mul_div_assoc, lt_sub_iff_add_lt, ← lt_sub_iff_add_lt']
    exact (div_lt_iff₀ hn').mpr (by linarith only [H'])
  have hε : 0 ≤ 1 - 2 * total x / (↑(n + 1 : ℕ) : ℝ) :=
    (pos_of_mul_pos_right (hb'.trans_lt hsep) hp.le).le
  exact ⟨n, hsep.trans_le ((mul_le_mul_of_nonneg_right (poisson_bracket hh x hx n).2.2.1 hε).trans
    (poisson_bracket hh x hx n).2.2.2)⟩

/-! ## Underdispersed design cutoff -/

private theorem poisson_product_max {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) {t : ℝ} (ht : 0 ≤ t) :
    let μ : ℝ := (∑ i, (x i : ℝ)) / h
    (∏ i, (t ^ x i / (x i).factorial * exp (-t))) ≤
      ∏ i, (μ ^ x i / (x i).factorial * exp (-μ)) := by
  intro μ
  let X := ∑ i, x i
  have hhr : 0 < (h : ℝ) := by exact_mod_cast hh
  have hXr : 0 < (X : ℝ) := by exact_mod_cast hX
  have he : μ * h = (X : ℝ) := by
    dsimp [μ, X]
    push_cast
    exact div_mul_cancel₀ _ hhr.ne'
  have hμ : 0 < μ := by nlinarith
  simp only [Finset.prod_mul_distrib, Finset.prod_div_distrib, Finset.prod_pow_eq_pow_sum,
    Finset.prod_const, Finset.card_univ, Fintype.card_fin, ← exp_nat_mul]
  have H : (t / μ) ^ X ≤ exp ((t / μ - 1) * X) := by
    rw [mul_comm, exp_nat_mul]
    exact pow_le_pow_left₀ (div_nonneg ht hμ.le)
      (by linarith [add_one_le_exp (t / μ - 1)]) _
  have hpow : t ^ X ≤ μ ^ X * exp ((t / μ - 1) * X) := by
    rw [div_pow, div_le_iff₀ (pow_pos hμ _)] at H
    simpa [mul_comm] using H
  calc
    _ ≤ (μ ^ X * exp ((t / μ - 1) * X)) / (∏ i, ((x i).factorial : ℝ)) *
        exp ((h : ℝ) * -t) := by gcongr
    _ = _ := by
      have E : (t / μ - 1) * (X : ℝ) + h * -t = h * -μ := by
        rw [← he]
        field_simp [hμ.ne']
        ring
      rw [← E, exp_add]
      ring

private theorem large_design_envelope {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    {S K N k : ℕ} (hS : (∑ i, x i) < S) (hK : S ≤ K) (hk : S ≤ k)
    (hc : ∀ i, Compatible K N k (x i)) :
    let C : ℕ := ∑ i, x i
    let b : ℝ := 1 - (C : ℝ) / S
    let t : ℝ := b ^ 2 * ((K : ℝ) * k / N)
    likelihood K N k x ≤
      (∏ i, (t ^ x i / (x i).factorial * exp (-t))) / (b ^ 3) ^ C := by
  let C : ℕ := ∑ i, x i
  let b : ℕ → ℝ := fun S ↦ 1 - (C : ℝ) / S
  let rate : ℝ := (K : ℝ) * k / N
  let t : ℝ := b S ^ 2 * rate
  have hSr : 0 < (S : ℝ) := by exact_mod_cast (show 0 < S by omega)
  have hbr : 0 < b S := sub_pos.mpr ((div_lt_one hSr).mpr (by exact_mod_cast hS))
  have hKN := (hc ⟨0, hh⟩).1
  have hkN := (hc ⟨0, hh⟩).2.1
  have hNr : 0 < (N : ℝ) := by exact_mod_cast (show 0 < N by omega)
  have ht : 0 ≤ t := by dsimp [t, rate]; positivity
  have hfac (i : Fin h) :
      mass K N k (x i) ≤
        (t ^ x i / (x i).factorial * exp (-t)) / (b S ^ 3) ^ x i := by
    let c := x i
    have hcC : c ≤ C := Finset.single_le_sum (fun _ _ ↦ Nat.zero_le _) (Finset.mem_univ i)
    have hcN : c < N := by omega
    have hdepl (j : ℕ) (hj : S ≤ j) :
        b S * (j : ℝ) ≤ (j : ℝ) - c := by
      have hjr : (S : ℝ) ≤ j := by exact_mod_cast hj
      have H := mul_le_mul_of_nonneg_left hjr (show 0 ≤ (C : ℝ) / S by positivity)
      have E : (C : ℝ) / S * S = C := div_mul_cancel₀ _ hSr.ne'
      have Hc : (c : ℝ) ≤ C := by exact_mod_cast hcC
      unfold b
      nlinarith
    have hn : b S ≤ 1 - (c : ℝ) / N := by
      have H := (le_div_iff₀ hNr).mpr (hdepl N (hK.trans hKN))
      rwa [sub_div, div_self hNr.ne'] at H
    have hmul : t ≤ (((K : ℝ) - c) * ((k : ℝ) - c)) / N := by
      dsimp [t, rate]
      apply (le_div_iff₀ hNr).mpr
      rw [← mul_div_assoc, div_mul_cancel₀ _ hNr.ne']
      rw [show b S ^ 2 * ((K : ℝ) * k) = (b S * K) * (b S * k) by ring]
      exact mul_le_mul (hdepl K hK) (hdepl k hk) (by positivity)
        ((by positivity : 0 ≤ b S * (K : ℝ)).trans (hdepl K hK))
    calc
      _ ≤ rate ^ c / ((c.factorial : ℝ) * (1 - (c : ℝ) / N) ^ c) *
          exp (-(((K : ℝ) - c) * ((k : ℝ) - c) / N)) :=
        Discrete4Hyper.poisson_envelope_mass (hc i) hcN
      _ ≤ rate ^ c / ((c.factorial : ℝ) * b S ^ c) * exp (-t) := by
        gcongr
      _ = _ := by
        change rate ^ c / ((c.factorial : ℝ) * b S ^ c) * exp (-t) =
          t ^ c / (c.factorial : ℝ) * exp (-t) / (b S ^ 3) ^ c
        rw [show t ^ c = (b S ^ 2) ^ c * rate ^ c from mul_pow _ _ _,
          show (b S ^ 3) ^ c = (b S ^ 2) ^ c * b S ^ c by
            rw [← mul_pow]
            ring]
        field_simp [hbr.ne']
  calc
    likelihood K N k x ≤
      ∏ i, (t ^ x i / (x i).factorial * exp (-t)) / (b S ^ 3) ^ x i :=
      Finset.prod_le_prod₀ (fun i _ ↦ by
        unfold mass
        split <;> positivity) (fun i _ ↦ hfac i)
    _ = _ := by rw [Finset.prod_div_distrib, Finset.prod_pow_eq_pow_sum]

section

open BinomialSize

private theorem profile_upper {n : ℕ} (x : Fin n → ℕ) (hμ : 0 < mean x)
    {N : ℕ} (hN : N ∈ feasible x) (hμN : mean x < N) :
    profile x N ≤ poissonLogLik x + n * (mean x) ^ 2 / N := by
  have hN' : 0 < (N : ℝ) := hμ.trans hμN
  let z := mean x * (N : ℝ)⁻¹
  have hz : 0 ≤ z := by positivity
  have hz' : z < 1 := by
    rw [show z = mean x / N by simp [z, div_eq_mul_inv]]
    exact (div_lt_one hN').mpr hμN
  have hm : entropyRemainder z ≤ z ^ 2 := by
    unfold entropyRemainder
    have H := log_le_sub_one_of_pos (sub_pos.mpr hz')
    have H' := mul_le_mul_of_nonneg_left H (sub_nonneg.mpr hz'.le)
    nlinarith only [H']
  have hj : (∑ i, ∑ j ∈ Finset.range (x i), log (1 - (j : ℝ) * (N : ℝ)⁻¹)) ≤ 0 := by
    refine Finset.sum_nonpos fun i _ ↦ Finset.sum_nonpos fun j hj ↦ ?_
    have hjN : (j : ℝ) ≤ N := by
      exact_mod_cast ((Finset.mem_range.mp hj).le.trans (hN i))
    rw [← div_eq_mul_inv]
    exact log_nonpos (sub_nonneg.mpr ((div_le_one hN').mpr hjN))
      (sub_le_self _ (by positivity))
  have hB := mul_le_mul_of_nonneg_left
    (div_le_div_of_nonneg_right hm (inv_nonneg.mpr hN'.le)) (Nat.cast_nonneg n)
  have he : (n : ℝ) * (z ^ 2 / (N : ℝ)⁻¹) = n * (mean x) ^ 2 / N := by
    dsimp [z]
    field_simp
  rw [he] at hB
  change poissonLogLik x + _ + (n : ℝ) * (entropyRemainder z / (N : ℝ)⁻¹) ≤ _
  linarith only [hj, hB]

end

private theorem feasible_iff {h : ℕ} (x : Fin h → ℕ) (d : ℕ) :
    d ∈ BinomialSize.feasible x ↔ largest x ≤ d := by
  change (∀ i, x i ≤ d) ↔ univ.sup x ≤ d
  rw [Finset.sup_le_iff]
  simp

private def faceGrid {h : ℕ} (x : Fin h → ℕ) (limit : ℕ) : Finset ℕ :=
  (range limit).filter (fun d ↦ largest x ≤ d)

private def faceBest {h : ℕ} (x : Fin h → ℕ) (limit : ℕ) : ℚ :=
  (faceGrid x limit).fold max 0 (faceQ x)

private theorem faceBest_ge {h : ℕ} (x : Fin h → ℕ) {limit d : ℕ}
    (hd : d ∈ BinomialSize.feasible x) (hlt : d < limit) :
    faceQ x d ≤ faceBest x limit :=
  (le_fold_max _).mpr (Or.inr
    ⟨d, mem_filter.mpr ⟨mem_range.mpr hlt, (feasible_iff x d).mp hd⟩, le_rfl⟩)

private theorem faceBest_attains {h : ℕ} (x : Fin h → ℕ) {limit : ℕ}
    (hp : 0 < faceBest x limit) :
    ∃ d ∈ faceGrid x limit, faceBest x limit = faceQ x d := by
  rcases (le_fold_max _).mp (le_rfl : faceBest x limit ≤ faceBest x limit) with h | ⟨d, hd, hl⟩
  · exact (not_lt_of_ge h hp).elim
  · exact ⟨d, hd, hl.antisymm (faceBest_ge x
      ((feasible_iff x d).mpr (mem_filter.mp hd).2) (mem_range.mp (mem_filter.mp hd).1))⟩

private theorem under_witness_exists {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : varianceQ x < meanQ x) :
    ∃ n, poissonUpper x n < faceBest x (n + 1) := by
  have hv' : BinomialSize.variance x < BinomialSize.mean x := by
    rw [← variance_cast, ← mean_cast]
    exact_mod_cast hv
  obtain ⟨d, hd, hstrict, _⟩ := ((MC2Binomial.all_free_finite_comparison hh x).2.2
    (mean_pos hh hx)).2 hv'
  have hlt : poisson x < (faceQ x d : ℝ) := by
    rw [← poisson_exp hh x hx, face_cast]
    change _ < Discrete.Binomial.sampleLikelihood x d (BinomialSize.mean x / d)
    rw [← BinomialSize.exp_profile_eq_sampleLikelihood x hh (mean_pos hh hx) hd]
    exact exp_lt_exp.mpr hstrict
  obtain ⟨n, hdn, hn⟩ := poisson_upper_separates hh x hx hlt d
  exact ⟨n, (Rat.cast_lt.mp hn).trans_le (faceBest_ge x hd (Nat.lt_succ_of_le hdn))⟩

private def underPrecision {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : varianceQ x < meanQ x) : ℕ :=
  Nat.find (under_witness_exists hh x hx hv)

private def separationCutoff (base exponent : ℕ) (lo hi : ℚ) : ℕ :=
  max (base + 1) (⌈(exponent : ℚ) * base * hi / (hi - lo)⌉₊+1)

private theorem separation_bound {base exponent N : ℕ} {lo hi : ℚ}
    (hl : lo < hi) (hN : separationCutoff base exponent lo hi ≤ N) :
    base < N ∧ (lo : ℝ) < (hi : ℝ) * (1 - (exponent : ℝ) * base / N) := by
  have hBN : base < N := (Nat.lt_succ_self _).trans_le ((le_max_left _ _).trans hN)
  have hn : 0 < (N : ℝ) := by exact_mod_cast (Nat.zero_lt_of_lt hBN)
  have hd : 0 < (hi : ℝ) - lo := sub_pos.mpr (by exact_mod_cast hl)
  have H := (lt_ceil_succ ((exponent : ℚ) * base * hi / (hi - lo))).trans_le
    (show ((⌈(exponent : ℚ) * base * hi / (hi - lo)⌉₊+1 : ℕ) : ℝ) ≤ N by
      exact_mod_cast (le_max_right _ _).trans hN)
  push_cast at H
  have H' := (div_lt_iff₀ hd).mp H
  refine ⟨hBN, ?_⟩
  rw [mul_sub, mul_one, ← mul_div_assoc, lt_sub_iff_add_lt, ← lt_sub_iff_add_lt']
  exact (div_lt_iff₀ hn).mpr (by linarith only [H'])

/-- Uniform design cutoff on the underdispersed branch. The strict face
witness is found by rational refinement over successively larger finite grids. -/
@[no_expose] def underDesignCutoff {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < ∑ i, x i) (hv : varianceQ x < meanQ x) : ℕ :=
  let n := underPrecision hh x hx hv
  separationCutoff (total x) (3 * total x) (poissonUpper x n) (faceBest x (n + 1))

/-- The two - design envelope is uniform in population, so the residual
large - design population grid is empty. -/
def underPopulationCutoff {h : ℕ} (_x : Fin h → ℕ) : ℕ := 0

/-- The all - free binomial face is obtained from a rational finite scan. -/
@[no_expose] def underFaceHeight {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < ∑ i, x i) (hv : varianceQ x < meanQ x) : ℚ :=
  faceBest x (underDesignCutoff hh x hx hv)

private theorem under_separation {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : varianceQ x < meanQ x) :
    let n := underPrecision hh x hx hv
    let B := faceBest x (n + 1)
    let S := underDesignCutoff hh x hx hv
    0 < (B : ℝ) ∧ total x < S ∧
      poisson x < (B : ℝ) * (1 - (3 : ℝ) * (total x) ^ 2 / S) := by
  intro n B S
  have hb : poissonUpper x n < B := Nat.find_spec (under_witness_exists hh x hx hv)
  have hP := (poisson_bracket hh x hx n).2.2.1
  have hp : 0 < (B : ℝ) := ((poisson_bracket hh x hx n).1.trans_le
    (poisson_bracket hh x hx n).2.1).trans (hP.trans_lt (by exact_mod_cast hb))
  have H := separation_bound hb (le_rfl : separationCutoff (total x) (3 * total x)
    (poissonUpper x n) B ≤ S)
  change total x < S ∧
    (poissonUpper x n : ℝ) < (B : ℝ) * (1 - ↑(3 * total x : ℕ) * total x / S) at H
  push_cast at H
  refine ⟨hp, H.1, hP.trans_lt (H.2.trans_eq ?_)⟩
  ring

private theorem under_large_design_loses {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : varianceQ x < meanQ x) {K N k : ℕ}
    (hc : ∀ i, Compatible K N k (x i)) (hK : underDesignCutoff hh x hx hv ≤ K)
    (hk : underDesignCutoff hh x hx hv ≤ k) :
    likelihood K N k x < (faceBest x (underPrecision hh x hx hv + 1) : ℝ) := by
  let S := underDesignCutoff hh x hx hv
  let b : ℝ := 1 - (total x : ℝ) / S
  let B : ℝ := faceBest x (underPrecision hh x hx hv + 1)
  obtain ⟨hB, hS, hsep⟩ := under_separation hh x hx hv
  change 0 < B at hB
  change total x < S at hS
  change poisson x < B * (1 - 3 * (total x) ^ 2 / S) at hsep
  have hSn : 0 < (S : ℝ) := by exact_mod_cast Nat.zero_lt_of_lt hS
  have hb : 0 < b := sub_pos.mpr ((div_lt_one hSn).mpr (by exact_mod_cast hS))
  have H : 1 - 3 * (total x : ℝ) ^ 2 / S ≤ (b ^ 3) ^ (total x) := by
    rw [← pow_mul]
    have H := one_add_mul_sub_le_pow (a := b) ((by norm_num : (-1 : ℝ) ≤ 0).trans hb.le)
      (3 * total x)
    simp only [b, sub_sub_cancel_left, mul_neg, Nat.cast_mul, Nat.cast_ofNat] at H
    convert H using 1
    ring
  have hL := large_design_envelope hh x hS hK hk hc
  apply hL.trans_lt
  apply (div_lt_iff₀ (by positivity : 0 < (b ^ 3) ^ total x)).mpr
  exact (poisson_product_max hh x hx (t := b ^ 2 * ((K : ℝ) * k / N)) (by positivity)).trans_lt
    (hsep.trans_le (mul_le_mul_of_nonneg_left H hB.le))

private theorem under_large_face_loses {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : varianceQ x < meanQ x) {d : ℕ}
    (hd : d ∈ BinomialSize.feasible x) (hds : underDesignCutoff hh x hx hv ≤ d) :
    (faceQ x d : ℝ) < (faceBest x (underPrecision hh x hx hv + 1) : ℝ) := by
  let S := underDesignCutoff hh x hx hv
  let A : ℝ := total x
  let μ := BinomialSize.mean x
  let B : ℝ := faceBest x (underPrecision hh x hx hv + 1)
  obtain ⟨hB, hS, hsep⟩ := under_separation hh x hx hv
  change 0 < B at hB
  change total x < S at hS
  change poisson x < B * (1 - 3 * A ^ 2 / S) at hsep
  have hμ := mean_pos hh hx
  have hh₁ : (1 : ℝ) ≤ h := by exact_mod_cast hh
  have hA : μ ≤ A := by
    have H := mul_le_mul_of_nonneg_left hh₁ hμ.le
    rw [mul_one, mean_mul_size hh x] at H
    exact H
  have hSd : (S : ℝ) ≤ d := by exact_mod_cast hds
  have hAS : A < S := by dsimp [A]; exact_mod_cast hS
  have hμd := hA.trans_lt (hAS.trans_le hSd)
  have hA' : 0 ≤ A := Nat.cast_nonneg _
  have hcap : (h : ℝ) * μ ^ 2 / d ≤ 3 * A ^ 2 / S := by
    rw [show (h : ℝ) * μ ^ 2 = A * μ by
      dsimp [A, μ]
      rw [← mean_mul_size hh x]
      ring]
    calc
      _ ≤ A ^ 2 / d := by gcongr; rw [pow_two]; gcongr
      _ ≤ A ^ 2 / S := by gcongr; exact hA'.trans_lt hAS
      _ ≤ _ := div_le_div_of_nonneg_right (by nlinarith [sq_nonneg A]) (Nat.cast_nonneg S)
  have hcomp := mul_le_mul_of_nonneg_left (sub_le_sub_left hcap 1) hB.le
  have hlog := profile_upper x hμ hd hμd
  let a := (h : ℝ) * μ ^ 2 / d
  have hdiff : poisson x < B * (1 - a) := hsep.trans_le hcomp
  have hexp : 1 - a ≤ exp (-a) := by linarith only [add_one_le_exp (-a)]
  have H : poisson x * exp a < B := by
    apply (mul_lt_mul_iff_left₀ (exp_pos (-a))).mp
    rw [mul_assoc, ← exp_add, add_neg_cancel, exp_zero, mul_one]
    exact hdiff.trans_le (mul_le_mul_of_nonneg_left hexp hB.le)
  rw [face_cast]
  change Discrete.Binomial.sampleLikelihood x d (BinomialSize.mean x / d) < _
  rw [← BinomialSize.exp_profile_eq_sampleLikelihood x hh hμ hd]
  have h := exp_le_exp.mpr hlog
  rw [exp_add, poisson_exp hh x hx] at h
  exact h.trans_lt H

private theorem under_face_attains {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : varianceQ x < meanQ x) :
    ∃ d ∈ faceGrid x (underDesignCutoff hh x hx hv),
      underFaceHeight hh x hx hv = faceQ x d ∧
      (∀ j ∈ BinomialSize.feasible x, faceQ x j ≤ underFaceHeight hh x hx hv) ∧
      (faceBest x (underPrecision hh x hx hv + 1) : ℝ) ≤ (underFaceHeight hh x hx hv : ℝ) := by
  let S := underDesignCutoff hh x hx hv
  let n := underPrecision hh x hx hv
  have hp : 0 < faceBest x (n + 1) := by
    exact_mod_cast (under_separation hh x hx hv).1
  obtain ⟨d, hd, hB⟩ := faceBest_attains x hp
  have hf : d ∈ BinomialSize.feasible x := (feasible_iff x d).mpr (mem_filter.mp hd).2
  have hdS : d < S := lt_of_not_ge fun h ↦ by
    have H := under_large_face_loses hh x hx hv hf h
    exact (lt_irrefl _) (hB ▸ H)
  have hBF : faceBest x (n + 1) ≤ underFaceHeight hh x hx hv :=
    hB ▸ faceBest_ge x hf hdS
  obtain ⟨j, hj, hF⟩ := faceBest_attains x (hp.trans_le hBF)
  refine ⟨j, hj, hF, ?_, by exact_mod_cast hBF⟩
  intro v hv'
  by_cases h : v < S
  · exact faceBest_ge x hv' h
  · have Ho := under_large_face_loses hh x hx hv hv' (le_of_not_gt h)
    exact (Rat.cast_lt.mp Ho).le.trans hBF

/-- A rational finite binomial scan supplies the largest binomial face.
Every compatible large - design urn is strictly below it, uniformly in N. -/
theorem under_cutoffs {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < ∑ i, x i) (hv : varianceQ x < meanQ x) :
    let S := underDesignCutoff hh x hx hv
    let F := underFaceHeight hh x hx hv
    (∃ d ∈ BinomialSize.feasible x, d < S ∧ F = faceQ x d ∧
      ∀ j ∈ BinomialSize.feasible x, faceQ x j ≤ F) ∧
    ∀ K N k, (∀ i, Compatible K N k (x i)) → S ≤ min K k →
      underPopulationCutoff x ≤ N → likelihood K N k x < (F : ℝ) := by
  intro S F
  obtain ⟨d, hd, hF, hbest, hBF⟩ := under_face_attains hh x hx hv
  refine ⟨⟨d, (feasible_iff x d).mpr (mem_filter.mp hd).2,
    mem_range.mp (mem_filter.mp hd).1, hF, hbest⟩, ?_⟩
  intro K N k hc hmin _
  exact (under_large_design_loses hh x hx hv hc
    (hmin.trans (min_le_left _ _)) (hmin.trans (min_le_right _ _))).trans_le hBF

/-! ## Jointly growing corner at or above Poisson dispersion -/

private theorem mean_le_total {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    BinomialSize.mean x ≤ total x := by
  have hh' : (1 : ℝ) ≤ h := by exact_mod_cast hh
  have hn : 0 ≤ BinomialSize.mean x := by simp only [BinomialSize.mean]; positivity
  simpa only [mul_one, mean_mul_size hh x] using mul_le_mul_of_nonneg_left hh' hn

private def rateEnvelopeConstant (A : ℕ) : ℕ := 4 * 8 ^ A * (A + 1).factorial

private def rateBound {h : ℕ} (x : Fin h → ℕ) : ℚ :=
  max ((total x : ℚ) + 1) ((rateEnvelopeConstant (total x) : ℚ) / poissonLower x 0 + 1)

private theorem rate_bounded {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < total x) {K N k : ℕ} (hc : ∀ i, Compatible K N k (x i))
    (hK : 2 * total x ≤ K) (hk : 2 * total x ≤ k) (hL : poisson x ≤ likelihood K N k x) :
    (K : ℝ) * k / N ≤ (rateBound x : ℝ) := by
  let A := total x
  let r : ℝ := (K : ℝ) * k / N
  let t := r / 4
  have hA : 0 < (A : ℝ) := by exact_mod_cast hX
  have hK' : 0 < K := by omega
  have hk' : 0 < k := by omega
  have hN : 0 < N := hK'.trans_le (hc ⟨0, hh⟩).1
  have ht : 0 < t := by dsimp only [t, r]; positivity
  have hmass := large_design_envelope hh x (S := 2 * A) (show A < 2 * A by omega) hK hk hc
  dsimp only at hmass
  have hb : (1 : ℝ) - (A : ℝ) / (↑(2 * A : ℕ) : ℝ) = 1 / 2 := by
    push_cast
    field_simp
    ring
  change likelihood K N k x ≤ _ at hmass
  rw [show (1 : ℝ) - (↑(∑ i, x i : ℕ) : ℝ) / (↑(2 * A : ℕ) : ℝ) = 1 / 2 from hb] at hmass
  have H : likelihood K N k x ≤
      (∏ i, t ^ x i / (x i).factorial * exp (-t)) / ((1 / 2 : ℝ) ^ 3) ^ A := by
    rw [show (1 / 2 : ℝ) ^ 2 * ((K : ℝ) * k / N) = t by dsimp [t, r]; ring] at hmass
    exact hmass
  have hprod : (∏ i, t ^ x i / (x i).factorial * exp (-t)) ≤ t ^ A * exp (-t) := by
    calc
      _ ≤ ∏ i : Fin h, t ^ x i * exp (-t) := by
        refine prod_le_prod₀ (fun _ _ ↦ by positivity) (fun i _ ↦ ?_)
        apply mul_le_mul_of_nonneg_right _ (exp_nonneg _)
        exact div_le_self (by positivity) (by exact_mod_cast (x i).factorial_pos)
      _ = t ^ A * (exp (-t)) ^ h := by
        simp only [A, total, prod_mul_distrib, prod_pow_eq_pow_sum, prod_const, card_univ,
          Fintype.card_fin]
      _ ≤ _ := by
        rw [← exp_nat_mul]
        gcongr
        have h1 : (1 : ℝ) ≤ h := by exact_mod_cast hh
        nlinarith only [mul_le_mul_of_nonneg_right h1 ht.le]
  have hpow := Real.pow_div_factorial_le_exp (x := t) ht.le (A + 1)
  rw [div_le_iff₀ (by positivity : 0 < ((A + 1).factorial : ℝ)), pow_succ] at hpow
  have hsup : t ^ A * exp (-t) ≤ ((A + 1).factorial : ℝ) / t := by
    rw [exp_neg, ← div_eq_mul_inv, div_le_div_iff₀ (exp_pos _) ht]
    exact hpow.trans_eq (mul_comm _ _)
  have hupper : likelihood K N k x ≤ (rateEnvelopeConstant A : ℝ) / r := by
    refine H.trans ((div_le_div_of_nonneg_right (hprod.trans hsup) (by positivity)).trans_eq ?_)
    rw [show ((1 / 2 : ℝ) ^ 3) = (8 : ℝ)⁻¹ by norm_num, inv_pow, div_inv_eq_mul]
    simp only [rateEnvelopeConstant, Nat.cast_mul, Nat.cast_pow, Nat.cast_ofNat]
    change ((A + 1).factorial : ℝ) / (r / 4) * 8 ^ A = 4 * 8 ^ A * ((A + 1).factorial : ℝ) / r
    rw [div_div_eq_mul_div]
    ring
  have hl := poisson_bracket hh x hX 0
  have hr : 0 < r := by dsimp [t] at ht; linarith
  have hr' : r ≤ (rateEnvelopeConstant A : ℝ) / (poissonLower x 0 : ℝ) := by
    apply (le_div_iff₀ hl.1).mpr
    rw [mul_comm]
    exact (le_div_iff₀ hr).mp (hl.2.1.trans (hL.trans hupper))
  have HU : (rateEnvelopeConstant A : ℝ) / (poissonLower x 0 : ℝ) ≤ (rateBound x : ℝ) := by
    have H : (rateEnvelopeConstant A : ℚ) / poissonLower x 0 ≤ rateBound x :=
      (le_add_of_nonneg_right zero_le_one).trans (le_max_right _ _)
    exact_mod_cast H
  exact hr'.trans HU

private theorem rateBound_ge_total {h : ℕ} (x : Fin h → ℕ) :
    (↑(total x) : ℝ) + 1 ≤ (rateBound x : ℝ) := by
  unfold rateBound
  exact_mod_cast (le_max_left ((total x : ℚ) + 1)
    ((rateEnvelopeConstant (total x) : ℚ) / poissonLower x 0 + 1))

private theorem exp_poisson_at {h : ℕ} (x : Fin h → ℕ) {r : ℝ} (hr : 0 < r) :
    exp (MC2HyperExpansion.poissonLogAt x r) = ∏ i, r ^ x i / (x i).factorial * exp (-r) := by
  unfold MC2HyperExpansion.poissonLogAt
  rw [exp_sum]
  apply prod_congr rfl
  intro i _
  rw [exp_sub, exp_sub, exp_nat_mul, exp_log hr,
    exp_log (by positivity : 0 < ((x i).factorial : ℝ)), exp_neg, div_eq_mul_inv]

private theorem mean_sum {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    (∑ i, (x i : ℝ)) = (h : ℝ) * BinomialSize.mean x := by
  unfold BinomialSize.mean
  field_simp

private theorem factorial_second {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    (∑ i, (x i : ℝ) * ((x i : ℝ) - 1)) =
      (h : ℝ) * (BinomialSize.variance x + (BinomialSize.mean x) ^ 2 - BinomialSize.mean x) := by
  let μ := BinomialSize.mean x
  have hpos : 0 < (h : ℝ) := Nat.cast_pos.mpr hh
  have hVar : (h : ℝ) * BinomialSize.variance x = ∑ i, ((x i : ℝ) - μ) ^ 2 := by
    unfold BinomialSize.variance
    field_simp
    rfl
  have H (i : Fin h) : ((x i : ℝ) - μ) ^ 2 = (x i : ℝ) ^ 2 - (2 * μ) * (x i : ℝ) + μ ^ 2 := by ring
  simp_rw [H, Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mean_sum hh x] at hVar
  simp_rw [mul_sub_one, ← pow_two, Finset.sum_sub_distrib, mean_sum hh x]
  linarith only [hVar, show (h : ℝ) * (BinomialSize.variance x + μ ^ 2 - μ) =
    h * BinomialSize.variance x + h * μ ^ 2 - h * μ by ring]

private noncomputable def f2 {h : ℕ} (x : Fin h → ℕ) : ℝ := (∑ i, (x i : ℝ) * ((x i : ℝ) - 1)) / h
private noncomputable def f3 {h : ℕ} (x : Fin h → ℕ) : ℝ :=
  (∑ i, (x i : ℝ) * ((x i : ℝ) - 1) * ((x i : ℝ) - 2)) / h

private theorem f2_nonneg {h : ℕ} (x : Fin h → ℕ) : 0 ≤ f2 x := by
  refine div_nonneg (sum_nonneg fun i _ ↦ ?_) (Nat.cast_nonneg h)
  by_cases hi : x i = 0
  · simp [hi]
  · have H : (1 : ℝ) ≤ x i := by exact_mod_cast Nat.pos_of_ne_zero hi
    exact mul_nonneg (Nat.cast_nonneg _) (sub_nonneg.mpr H)

private theorem f3_nonneg {h : ℕ} (x : Fin h → ℕ) : 0 ≤ f3 x := by
  refine div_nonneg (sum_nonneg fun i _ ↦ ?_) (Nat.cast_nonneg h)
  by_cases hi : 2 ≤ x i
  · have H : (2 : ℝ) ≤ x i := by exact_mod_cast hi
    exact mul_nonneg (mul_nonneg (Nat.cast_nonneg _) (by linarith)) (by linarith)
  · have H : x i = 0 ∨ x i = 1 := by omega
    rcases H with H | H <;> norm_num [H]

private theorem f2_eq {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (he : BinomialSize.variance x = BinomialSize.mean x) : f2 x = (BinomialSize.mean x) ^ 2 := by
  rw [f2, factorial_second hh x, he, add_sub_cancel_left, mul_div_cancel_left₀ _
    (Nat.cast_ne_zero.mpr hh.ne')]

private theorem quad_eq {h : ℕ} (x : Fin h → ℕ) (r a b : ℝ) :
    MC2HyperExpansion.quadraticCorrection x r a b =
      r ^ 2 * a * b / 2 - r ^ 3 * ((a ^ 2 + b ^ 2) / 3 + a * b / 2) -
        (a ^ 2 + b ^ 2) * (f3 x / 6 + f2 x / 4) -
        r * a * b * (f2 x / 2 + BinomialSize.mean x) +
        BinomialSize.mean x * r ^ 2 * (a + b) ^ 2 / 2 := rfl

private theorem quad_scale {h : ℕ} (x : Fin h → ℕ) (r w a b : ℝ) :
    MC2HyperExpansion.quadraticCorrection x r (w * a) (w * b) =
      w ^ 2 * MC2HyperExpansion.quadraticCorrection x r a b := by
  simp only [quad_eq]
  ring

private theorem normalized_weights {a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) (hab : a + b = 1) :
    a * b ≤ 1 ∧ (a ^ 2 + b ^ 2) / 3 + a * b / 2 ≤ 1 := by
  have H := congrArg (fun y : ℝ ↦ y ^ 2) hab
  constructor <;> nlinarith only [H, sq_nonneg a, sq_nonneg b, mul_nonneg ha hb]

private theorem quad_upper {h : ℕ} (x : Fin h → ℕ) {r U a b : ℝ}
    (hr : 0 ≤ r) (hrU : r ≤ U) (hμ : 0 ≤ BinomialSize.mean x)
    (hμU : BinomialSize.mean x ≤ U) (ha : 0 ≤ a) (hb : 0 ≤ b) (hab : a + b = 1) :
    MC2HyperExpansion.quadraticCorrection x r a b ≤ (1 + U) * U ^ 2 := by
  have hU := hr.trans hrU
  have hsq : r ^ 2 ≤ U ^ 2 := pow_le_pow_left₀ hr hrU 2
  have h1 : r ^ 2 * a * b ≤ U ^ 2 := by
    rw [mul_assoc]
    exact (mul_le_mul_of_nonneg_left (normalized_weights ha hb hab).1 (sq_nonneg r)).trans
      (by simpa using hsq)
  have h2 : BinomialSize.mean x * r ^ 2 ≤ U * U ^ 2 :=
    mul_le_mul hμU hsq (sq_nonneg r) hU
  rw [quad_eq, hab]
  nlinarith only [h1, h2, sq_nonneg U, mul_nonneg hU (sq_nonneg U),
    show 0 ≤ r ^ 3 * ((a ^ 2 + b ^ 2) / 3 + a * b / 2) by positivity,
    show 0 ≤ (a ^ 2 + b ^ 2) * (f3 x / 6 + f2 x / 4) from
      mul_nonneg (by positivity) (add_nonneg
        (div_nonneg (f3_nonneg x) (by norm_num)) (div_nonneg (f2_nonneg x) (by norm_num))),
    show 0 ≤ r * a * b * (f2 x / 2 + BinomialSize.mean x) from
      mul_nonneg (by positivity) (add_nonneg (div_nonneg (f2_nonneg x) (by norm_num)) hμ)]

private theorem abs_squares {r μ U : ℝ} (hr : 0 ≤ r) (hμ : 0 ≤ μ) (hrU : r ≤ U) (hμU : μ ≤ U) :
    |r ^ 2 - μ ^ 2| ≤ (2 * U)*|r - μ| := by
  rw [show r ^ 2 - μ ^ 2 = (r + μ) * (r - μ) by ring, abs_mul, abs_of_nonneg (add_nonneg hr hμ)]
  exact mul_le_mul_of_nonneg_right (by linarith only [hrU, hμU]) (abs_nonneg _)

private theorem abs_cubes {r μ U : ℝ} (hr : 0 ≤ r) (hμ : 0 ≤ μ) (hrU : r ≤ U) (hμU : μ ≤ U) :
    |r ^ 3 - μ ^ 3| ≤ (3 * U ^ 2)*|r - μ| := by
  rw [show r ^ 3 - μ ^ 3 = (r ^ 2 + r * μ + μ ^ 2) * (r - μ) by ring,
    abs_mul, abs_of_nonneg (by positivity)]
  apply mul_le_mul_of_nonneg_right _ (abs_nonneg _)
  nlinarith only [pow_le_pow_left₀ hr hrU 2, pow_le_pow_left₀ hμ hμU 2,
    mul_le_mul hrU hμU hμ (hr.trans hrU)]

private theorem equi_quad_rate {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) {r U a b : ℝ}
    (he : BinomialSize.variance x = BinomialSize.mean x)
    (hr : 0 ≤ r) (hrU : r ≤ U) (hμ : 0 ≤ BinomialSize.mean x)
    (hμU : BinomialSize.mean x ≤ U) (hU : 1 ≤ U)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hab : a + b = 1) :
    MC2HyperExpansion.quadraticCorrection x r a b ≤
      -(BinomialSize.mean x) ^ 2 / 12 + 8 * U ^ 2*|r - BinomialSize.mean x| := by
  let μ := BinomialSize.mean x
  let D := |r - μ|
  let X := a * b
  let Y := (a ^ 2 + b ^ 2) / 3 + a * b / 2
  let Z := μ ^ 2 / 2 + μ
  have hD : 0 ≤ D := abs_nonneg _
  have hU' : 0 ≤ U := by linarith only [hU]
  have hUs : U ≤ U ^ 2 := by nlinarith only [mul_le_mul_of_nonneg_left hU hU']
  have hX : 0 ≤ X := mul_nonneg ha hb
  have hY : 0 ≤ Y := by dsimp [Y]; positivity
  obtain ⟨hX₁, hY₁⟩ := normalized_weights ha hb hab
  change X ≤ 1 at hX₁
  change Y ≤ 1 at hY₁
  have hZ : 0 ≤ Z := by dsimp [Z]; positivity
  have hZ' : Z ≤ 2 * U ^ 2 := by
    dsimp only [Z]
    nlinarith only [pow_le_pow_left₀ hμ hμU 2, hμU, hUs, sq_nonneg U]
  have hsq := abs_squares hr hμ hrU hμU
  have hcb := abs_cubes hr hμ hrU hμU
  change |r ^ 2 - μ ^ 2| ≤ (2 * U) * D at hsq
  change |r ^ 3 - μ ^ 3| ≤ (3 * U ^ 2) * D at hcb
  have h1 : (r ^ 2 - μ ^ 2) * X ≤ (2 * U) * D :=
    (mul_le_mul (le_abs_self _) hX₁ hX (abs_nonneg _)).trans (by simpa using hsq)
  have h2 : -(r ^ 3 - μ ^ 3) * Y ≤ (3 * U ^ 2) * D :=
    (mul_le_mul (neg_le_abs _) hY₁ hY (abs_nonneg _)).trans (by simpa using hcb)
  have h3 : -(r - μ) * X * Z ≤ (2 * U ^ 2) * D := by
    have H : -(r - μ) * X ≤ D := (mul_le_mul (neg_le_abs _) hX₁ hX hD).trans_eq (mul_one _)
    exact (mul_le_mul H hZ' hZ hD).trans_eq (mul_comm _ _)
  have h4 : μ * (r ^ 2 - μ ^ 2) ≤ (2 * U ^ 2) * D := by
    calc
      _ ≤ μ * |r ^ 2 - μ ^ 2| := mul_le_mul_of_nonneg_left (le_abs_self _) hμ
      _ ≤ U * ((2 * U) * D) := mul_le_mul hμU hsq (abs_nonneg _) hU'
      _ = _ := by ring
  have hUD := mul_le_mul_of_nonneg_right hUs hD
  have hquad : MC2HyperExpansion.quadraticCorrection x μ a b ≤ -μ ^ 2 / 12 := by
    have H := D6HyperPoisson.equidispersion_quadratic_bound hh x he ha hb
    change _ ≤ -(μ ^ 2 * (a + b) ^ 2) / 12 at H
    rw [hab, one_pow, mul_one] at H
    rw [quad_eq, hab]
    simp only [f2, f3, μ, one_pow, mul_one] at H ⊢
    nlinarith only [H]
  have hdiff : MC2HyperExpansion.quadraticCorrection x r a b -
      MC2HyperExpansion.quadraticCorrection x μ a b =
      (r ^ 2 - μ ^ 2) * X / 2 - (r ^ 3 - μ ^ 3) * Y - (r - μ) * X * Z +
        μ * (r ^ 2 - μ ^ 2) / 2 := by
    simp only [quad_eq, f2_eq hh x he, hab]
    dsimp only [X, Y, Z, μ]
    ring
  linarith only [hquad, hdiff, h1, h2, h3, h4, hUD, mul_nonneg (sq_nonneg U) hD]

private def cornerThreshold {h : ℕ} (x : Fin h → ℕ) : ℚ :=
  let U := rateBound x
  let μ := meanQ x
  let δ := varianceQ x - μ
  let R := (1 + U) * U ^ 3
  let B := (1 + U) * U ^ 2 + R
  let ε := μ ^ 2 / (192 * U ^ 2)
  max (4 * U) (max 2 (if 0 < δ then 8 * B / δ else max (8 * B / ε ^ 2) (96 * R / μ ^ 2)))

private def cornerCutoff {h : ℕ} (x : Fin h → ℕ) : ℕ :=
  max (2 * total x) (⌈cornerThreshold x⌉₊+1)

private theorem corner_loses {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < total x) (hV : meanQ x ≤ varianceQ x) {K N k : ℕ}
    (hc : ∀ i, Compatible K N k (x i))
    (hK : cornerCutoff x ≤ K) (hk : cornerCutoff x ≤ k) :
    likelihood K N k x < poisson x := by
  by_contra! hL
  let S := cornerCutoff x
  let U : ℝ := rateBound x
  let μ := BinomialSize.mean x
  let δ := BinomialSize.variance x - μ
  let R := (1 + U) * U ^ 3
  let B := (1 + U) * U ^ 2 + R
  let ε := μ ^ 2 / (192 * U ^ 2)
  let r : ℝ := (K : ℝ) * k / N
  let u := (k : ℝ)⁻¹
  let v := (K : ℝ)⁻¹
  let w := u + v
  have hSbase : 2 * total x ≤ S := le_max_left _ _
  have hK' : 0 < K := by omega
  have hk' : 0 < k := by omega
  have hN' := hK'.trans_le (hc ⟨0, hh⟩).1
  have hS : 0 < (S : ℝ) := by
    exact_mod_cast (show 0 < S by omega)
  have hr : 0 < r := by dsimp only [r]; positivity
  have hrU : r ≤ U := rate_bounded hh x hX hc (hSbase.trans hK) (hSbase.trans hk) hL
  have hμ : 0 < μ := mean_pos hh hX
  have hU : 1 ≤ U := by linarith only [rateBound_ge_total x, Nat.cast_nonneg (α := ℝ) (total x)]
  have hU' : 0 < U := zero_lt_one.trans_le hU
  have hμU : μ ≤ U := by linarith only [mean_le_total hh x, rateBound_ge_total x]
  have hδ : 0 ≤ δ := by
    apply sub_nonneg.mpr
    change BinomialSize.mean x ≤ BinomialSize.variance x
    rw [← mean_cast, ← variance_cast]
    exact_mod_cast hV
  have hR : 0 < R := by dsimp only [R]; positivity
  have hB : 0 < B := by dsimp only [B]; positivity
  have hε : 0 < ε := by dsimp only [ε]; positivity
  have hu : 0 < u := by dsimp only [u]; positivity
  have hv : 0 < v := by dsimp only [v]; positivity
  have hw : 0 < w := add_pos hu hv
  have hws : w ≤ 2 / (S : ℝ) := by
    have H : u ≤ (S : ℝ)⁻¹ := inv_anti₀ hS (by exact_mod_cast hk)
    have J : v ≤ (S : ℝ)⁻¹ := inv_anti₀ hS (by exact_mod_cast hK)
    rw [div_eq_mul_inv, two_mul]
    exact add_le_add H J
  have hthr :
      max (4 * U) (max 2 (if 0 < δ then 8 * B / δ else max (8 * B / ε ^ 2) (96 * R / μ ^ 2))) <
        (S : ℝ) := by
    have H := (lt_ceil_succ (cornerThreshold x)).trans_le
      (show ((⌈cornerThreshold x⌉₊+1 : ℕ) : ℝ) ≤ S by exact_mod_cast le_max_right _ _)
    have hiff : (0 < varianceQ x - meanQ x) ↔ 0 < δ := by
      rw [← Rat.cast_pos (K := ℝ), Rat.cast_sub, variance_cast, mean_cast]
    by_cases Hδ : 0 < varianceQ x - meanQ x
    · rw [ite_eq_left (hiff.mp Hδ)]
      simpa only [cornerThreshold, ite_eq_left Hδ, Rat.cast_max, Rat.cast_mul, Rat.cast_ofNat,
        Rat.cast_add, Rat.cast_div, Rat.cast_pow, Rat.cast_sub, Rat.cast_one, variance_cast,
        mean_cast] using H
    · rw [ite_eq_right (fun h ↦ Hδ (hiff.mpr h))]
      simpa only [cornerThreshold, ite_eq_right Hδ, Rat.cast_max, Rat.cast_mul, Rat.cast_ofNat,
        Rat.cast_add, Rat.cast_div, Rat.cast_pow, Rat.cast_one, mean_cast] using H
  have hroom (c d : ℝ) (hc : 0 ≤ c) (hd : 0 < d) (hD : 2 * c / d < (S : ℝ)) :
      w * c < d := by
    apply (mul_le_mul_of_nonneg_right hws hc).trans_lt
    rw [div_mul_eq_mul_div]
    apply (div_lt_iff₀ hS).mpr
    exact ((div_lt_iff₀ hd).mp hD).trans_eq (mul_comm _ _)
  have hw1 : w < 1 := by
    have H : (2 : ℝ) < S := ((le_max_left _ _).trans (le_max_right _ _)).trans_lt hthr
    simpa only [mul_one] using hroom 1 1 zero_le_one zero_lt_one (by simpa using H)
  have hwU : w * U < 1 / 2 := hroom U (1 / 2) hU'.le (by norm_num) (by
    rw [show (2:ℝ) * U / (1 / 2) = 4 * U by ring]
    exact (le_max_left _ _).trans_lt hthr)
  have hsmall : ((K : ℝ) + k) / N ≤ 1 / 2 := by
    rw [show ((K : ℝ) + k) / N = w * r by
      dsimp only [w, r, u, v]
      field_simp]
    exact (mul_le_mul_of_nonneg_left hrU hw.le).trans hwU.le
  let a := u / w
  let b := v / w
  have ha : 0 ≤ a := div_nonneg hu.le hw.le
  have hb : 0 ≤ b := div_nonneg hv.le hw.le
  have hab : a + b = 1 := by
    dsimp only [a, b]
    rw [← add_div, div_self hw.ne']
  let Q := MC2HyperExpansion.quadraticCorrection x r a b
  have hquad : MC2HyperExpansion.quadraticCorrection x r u v = w ^ 2 * Q := by
    have hwa : w * a = u := by dsimp only [a]; field_simp
    have hwb : w * b = v := by dsimp only [b]; field_simp
    conv_lhs => rw [← hwa, ← hwb]
    exact quad_scale x r w a b
  have hrem : (1 / 2 + μ) * r ^ 3 ≤ R := by
    have H : (1 / 2 + μ : ℝ) ≤ 1 + U := by linarith only [hμU]
    exact mul_le_mul H (pow_le_pow_left₀ hr.le hrU 3) (by positivity) (by positivity)
  have H := MC2HyperExpansion.log_likelihood_upper hh x hK' hk' hc hsmall
  change (log (likelihood K N k x) - MC2HyperExpansion.poissonLogAt x r) / h ≤
    -w / 2 * ((r - μ) ^ 2 + BinomialSize.variance x - μ) +
      MC2HyperExpansion.quadraticCorrection x r u v + (1 / 2 + μ) * r ^ 3 * w ^ 3 at H
  rw [hquad] at H
  have hupper : (log (likelihood K N k x) - MC2HyperExpansion.poissonLogAt x r) / h ≤
      w * (-((r - μ) ^ 2 + δ) / 2 + w * (Q + R * w)) := by
    have H' := mul_le_mul_of_nonneg_right hrem (pow_nonneg hw.le 3)
    dsimp only [δ]
    nlinarith only [H, H']
  have hQB : Q + R * w ≤ B := by
    have H := quad_upper x hr.le hrU hμ.le hμU ha hb hab
    have H' := mul_le_mul_of_nonneg_left hw1.le hR.le
    dsimp only [B, Q]
    linarith only [H, H']
  have htail : (if 0 < δ then 8 * B / δ else max (8 * B / ε ^ 2) (96 * R / μ ^ 2)) < (S : ℝ) :=
    ((le_max_right _ _).trans (le_max_right _ _)).trans_lt hthr
  have hsign : -((r - μ) ^ 2 + δ) / 2 + w * (Q + R * w) < 0 := by
    by_cases hδ' : 0 < δ
    · rw [ite_eq_left hδ'] at htail
      have H := hroom B (δ / 4) hB.le (by positivity) (by
        rw [show 2 * B / (δ / 4)=8 * B / δ by ring_nf]
        exact htail)
      have H' := mul_le_mul_of_nonneg_left hQB hw.le
      nlinarith only [H, H', sq_nonneg (r - μ), hδ']
    · have hδ₀ : δ = 0 := le_antisymm (le_of_not_gt hδ') hδ
      have he : BinomialSize.variance x = μ := sub_eq_zero.mp hδ₀
      rw [ite_eq_right hδ'] at htail
      by_cases hnear : |r - μ| ≤ ε
      · have H := equi_quad_rate hh x he hr.le hrU hμ.le hμU hU ha hb hab
        have HQ : Q ≤ -μ ^ 2 / 24 := by
          have H' := mul_le_mul_of_nonneg_left hnear (show 0 ≤ 8 * U ^ 2 by positivity)
          rw [show 8 * U ^ 2 * ε = μ ^ 2 / 24 by
            dsimp only [ε]
            field_simp [hU'.ne']
            ring] at H'
          exact H.trans (by linarith only [H'])
        have Hr := hroom R (μ ^ 2 / 48) hR.le (by positivity) (by
          rw [show 2 * R / (μ ^ 2 / 48)=96 * R / μ ^ 2 by ring_nf]
          exact (le_max_right _ _).trans_lt htail)
        have H' : Q + R * w < 0 := by nlinarith only [HQ, Hr, sq_pos_of_pos hμ]
        rw [hδ₀, add_zero]
        exact add_neg_of_nonpos_of_neg (by nlinarith only [sq_nonneg (r - μ)])
          (mul_neg_of_pos_of_neg hw H')
      · have H := hroom B (ε ^ 2 / 4) hB.le (by positivity) (by
          rw [show 2 * B / (ε ^ 2 / 4)=8 * B / ε ^ 2 by ring_nf]
          exact (le_max_left _ _).trans_lt htail)
        have H' := mul_le_mul_of_nonneg_left hQB hw.le
        have hdist : ε ^ 2 ≤ (r - μ) ^ 2 := by
          simpa only [sq_abs] using pow_le_pow_left₀ hε.le (le_of_not_ge hnear) 2
        nlinarith only [H, H', hdist, hδ₀, sq_pos_of_pos hε]
  have hPois : MC2HyperExpansion.poissonLogAt x r ≤ MC2HyperExpansion.poissonLogAt x μ := by
    rw [← exp_le_exp, exp_poisson_at x hr, exp_poisson_at x hμ]
    exact poisson_product_max hh x hX hr.le
  have hlog : MC2HyperExpansion.poissonLogAt x μ ≤ log (likelihood K N k x) := by
    rw [← log_exp (MC2HyperExpansion.poissonLogAt x μ), exp_poisson_at x hμ]
    exact log_le_log ((poisson_bracket hh x hX 0).1.trans_le (poisson_bracket hh x hX 0).2.1) hL
  exact (mul_neg_of_pos_of_neg hw hsign).not_ge
    ((div_nonneg (sub_nonneg.mpr (hPois.trans hlog)) (Nat.cast_nonneg h)).trans hupper)

/-! ## Fixed - design tail and the Poisson population cutoff -/

section

open BinomialSize Set

private theorem pow_mul_pow_eq_aggregate (s f : ℕ) {p : ℝ} (hp : p ∈ Set.Icc 0 1) :
    p ^ s * (1 - p) ^ f = Discrete.Binomial.likelihood s f p := by
  by_cases h₀ : p = 0
  · subst p
    cases s <;> simp [Discrete.Binomial.likelihood, Nat.cast_add_one_ne_zero]
  by_cases h₁ : p = 1
  · subst p
    cases f <;> simp [Discrete.Binomial.likelihood, Nat.cast_add_one_ne_zero]
  have hp₀ : 0 < p := lt_of_le_of_ne hp.1 (Ne.symm h₀)
  have hp₁ : 0 < 1 - p := sub_pos.mpr (lt_of_le_of_ne hp.2 h₁)
  rw [Discrete.Binomial.likelihood, ite_eq_right (by simp [h₀, h₁]), exp_add,
    ← log_pow, ← log_pow, exp_log (pow_pos hp₀ _), exp_log (pow_pos hp₁ _)]

private theorem sample_eq_aggregate {m N : ℕ} (x : Fin m → ℕ) (hm : 0 < m)
    (hx : N ∈ feasible x) {p : ℝ} (hp : p ∈ Set.Icc 0 1) :
    Discrete.Binomial.sampleLikelihood x N p =
      (∏ i, (N.choose (x i) : ℝ)) *
        Discrete.Binomial.likelihood ((m : ℝ) * mean x) (m * (N - mean x)) p := by
  unfold Discrete.Binomial.sampleLikelihood
  simp_rw [mul_assoc, prod_mul_distrib, prod_pow_eq_pow_sum]
  rw [pow_mul_pow_eq_aggregate _ _ hp]
  have hs : (↑(∑ i, x i) : ℝ) = m * mean x := by
    rw [Nat.cast_sum, show (∑ i, (x i : ℝ)) = (m : ℝ) * mean x from mean_sum hm x]
  have hf : (↑(∑ i, (N - x i)) : ℝ) = m * ((N : ℝ) - mean x) := by
    rw [Nat.cast_sum]
    have hcast (i : Fin m) : ((N - x i : ℕ) : ℝ) = (N : ℝ) - x i := Nat.cast_sub (hx i)
    simp_rw [hcast]
    rw [sum_sub_distrib, show (∑ i, (x i : ℝ)) = (m : ℝ) * mean x from mean_sum hm x]
    simp [nsmul_eq_mul, mul_sub]
  rw [hs, hf]

private theorem fixed_size_profile {m N : ℕ} (x : Fin m → ℕ) (hm : 0 < m)
    (hmean : 0 < mean x) (hN : N ∈ feasible x) :
    mean x / N ∈ Set.Icc 0 1 ∧
      ∀ p ∈ Set.Icc 0 1,
        IsMaxOn (Discrete.Binomial.sampleLikelihood x N) (Set.Icc 0 1) p ↔ p = mean x / N := by
  have hμN : mean x ≤ N := Discrete.avg_le x hN
  have hNr : 0 < (N : ℝ) := hmean.trans_le hμN
  have hp : mean x / N ∈ Set.Icc 0 1 := ⟨by positivity, (div_le_one hNr).2 hμN⟩
  have hs : 0 ≤ (m : ℝ) * mean x := by positivity
  have hf : 0 ≤ (m : ℝ) * ((N : ℝ) - mean x) := by positivity
  have htotal : (m : ℝ) * mean x + m * ((N : ℝ) - mean x) = m * N := by ring
  have ht : 0 < (m : ℝ) * mean x + m * ((N : ℝ) - mean x) := by
    rw [htotal]
    positivity
  have he : ((m : ℝ) * mean x) / (m * mean x + m * ((N : ℝ) - mean x)) =
      mean x / N := by
    rw [htotal]
    have hm' : (m : ℝ) ≠ 0 := by exact_mod_cast hm.ne'
    field_simp
  have hc : 0 < ∏ i, (N.choose (x i) : ℝ) :=
    prod_pos fun i _ ↦ by exact_mod_cast Nat.choose_pos (hN i)
  refine ⟨hp, fun p hpp ↦ ?_⟩
  have h := Discrete.Binomial.fixed_size_mle hs hf ht p hpp
  rw [he] at h
  rw [← h]
  constructor
  · intro hmax q hq
    have hle := hmax hq
    change Discrete.Binomial.sampleLikelihood x N q ≤
      Discrete.Binomial.sampleLikelihood x N p at hle
    rw [sample_eq_aggregate x hm hN hq, sample_eq_aggregate x hm hN hpp] at hle
    exact le_of_mul_le_mul_left hle hc
  · intro hmax q hq
    change Discrete.Binomial.sampleLikelihood x N q ≤
      Discrete.Binomial.sampleLikelihood x N p
    rw [sample_eq_aggregate x hm hN hq, sample_eq_aggregate x hm hN hpp]
    exact mul_le_mul_of_nonneg_left (hmax hq) hc.le

end

private theorem mass_falling {K N k c : ℕ} (hK : K ≤ N) (hk : k ≤ N) (hc : c ≤ k) :
    mass K N k c =
      (k.choose c : ℝ) * K.descFactorial c * (N - K).descFactorial (k - c) /
        N.descFactorial k := by
  by_cases h : Compatible K N k c
  · rw [mass_choose h]
    have hd (a b : ℕ) : (a.descFactorial b : ℝ) = b.factorial * (a.choose b : ℝ) := by
      rw [Nat.descFactorial_eq_factorial_mul_choose, Nat.cast_mul]
    rw [hd, hd, hd]
    have e : (k.choose c : ℝ) * c.factorial * (k - c).factorial = k.factorial := by
      exact_mod_cast Nat.choose_mul_factorial_mul_factorial hc
    have hn : (N.choose k : ℝ) ≠ 0 := (Nat.cast_pos.mpr (Nat.choose_pos hk)).ne'
    field_simp [hn]
    linear_combination - ((K.choose c : ℝ) * ((N - K).choose (k - c) : ℝ)) * e
  · rw [mass, ite_eq_right h]
    by_cases hcK : c ≤ K
    · have hs : N - K < k - c := by
        unfold Compatible at h
        omega
      simp [Nat.descFactorial_of_lt hs]
    · simp [Nat.descFactorial_of_lt (Nat.lt_of_not_ge hcK)]

section

open Discrete4Hyper

private noncomputable def correction (N k : ℕ) : ℝ := (N : ℝ) ^ k / N.descFactorial k

private theorem mass_bound {K N k c : ℕ} (hK : K ≤ N) (hk : k ≤ N) (hN : 0 < N) :
    mass K N k c ≤ binomialFace k c ((K : ℝ) / N) * correction N k := by
  have hNr : 0 < (N : ℝ) := Nat.cast_pos.mpr hN
  have hD : 0 < (N.descFactorial k : ℝ) := Nat.cast_pos.mpr (Nat.descFactorial_pos.mpr hk)
  by_cases hc : c ≤ k
  · rw [mass_falling hK hk hc, correction, binomialFace]
    have he : (N : ℝ) ^ k = (N : ℝ) ^ c * (N : ℝ) ^ (k - c) := by
      rw [← pow_add, Nat.add_sub_of_le hc]
    have ha : 1 - (K : ℝ) / N = ((N - K : ℕ) : ℝ) / N := by
      rw [Nat.cast_sub hK, sub_div, div_self hNr.ne']
    rw [ha, div_pow, div_pow, he]
    have hr (a b : ℝ) : ((k.choose c : ℝ) * (a / (N : ℝ) ^ c) *
        (b / (N : ℝ) ^ (k - c))) * ((N : ℝ) ^ c * (N : ℝ) ^ (k - c) / N.descFactorial k) =
        (k.choose c : ℝ) * a * b / N.descFactorial k := by
      field_simp [hNr.ne', hD.ne']
    rw [hr]
    apply div_le_div_of_nonneg_right _ hD.le
    have hcast (a b : ℕ) : (a.descFactorial b : ℝ) ≤ (a : ℝ) ^ b := by
      exact_mod_cast Nat.descFactorial_le_pow a b
    exact mul_le_mul
      (mul_le_mul_of_nonneg_left (hcast K c) (Nat.cast_nonneg _))
      (hcast (N - K) (k - c)) (Nat.cast_nonneg _) (by positivity)
  · rw [mass, ite_eq_right (fun h ↦ hc h.2.2.2.1)]
    simp [binomialFace, Nat.choose_eq_zero_of_lt (Nat.lt_of_not_ge hc)]

end

private theorem mass_nonneg (K N d c : ℕ) : 0 ≤ mass K N d c := by
  unfold mass
  split <;> positivity

private theorem likelihood_nonneg {h : ℕ} (x : Fin h → ℕ) (K N d : ℕ) :
    0 ≤ likelihood K N d x :=
  prod_nonneg fun i _ ↦ mass_nonneg K N d (x i)

private theorem fixed_tail_loses {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) {d : ℕ} (hd : d ∈ BinomialSize.feasible x)
    {H : ℚ} (hF : faceQ x d < H) {K N : ℕ} (hK : K ≤ N)
    (hcut : separationCutoff d (h * d) (faceQ x d) H ≤ N) :
    likelihood K N d x < (H : ℝ) := by
  let b := (1 : ℝ) - (d : ℝ) / N
  obtain ⟨hdN, hSep⟩ := separation_bound hF hcut
  have hN : 0 < (N : ℝ) := by exact_mod_cast Nat.zero_lt_of_lt hdN
  have hb : 0 < b := sub_pos.mpr ((div_lt_one hN).mpr (by exact_mod_cast hdN))
  have hDF : 0 < (N.descFactorial d : ℝ) :=
    Nat.cast_pos.mpr (Nat.descFactorial_pos.mpr hdN.le)
  have hdl : (N - d) ^ d ≤ N.descFactorial d := by
    rw [Nat.descFactorial_eq_prod_range]
    have H : (N - d) ^ d = ∏ _ ∈ range d, (N - d) := by simp
    rw [H]
    exact prod_le_prod fun j hj ↦ Nat.sub_le_sub_left (mem_range.mp hj).le _
  have hdl' : ((N : ℝ) - d) ^ d ≤ (N.descFactorial d : ℝ) := by
    rw [← Nat.cast_sub hdN.le]
    exact_mod_cast hdl
  have hcorr : correction N d ≤ (b ^ d)⁻¹ := by
    have he : b = ((N : ℝ) - d) / N := by dsimp only [b]; rw [sub_div, div_self hN.ne']
    rw [he, div_pow, inv_div, correction]
    exact div_le_div_of_nonneg_left (by positivity)
      (pow_pos (sub_pos.mpr (by exact_mod_cast hdN)) _) hdl'
  have hprob : (K : ℝ) / N ∈ Set.Icc 0 1 := ⟨by positivity,
    (div_le_one hN).mpr (by exact_mod_cast hK)⟩
  obtain ⟨hp, hm⟩ := fixed_size_profile x hh (mean_pos hh hx) hd
  have hmax := (hm _ hp).mpr rfl hprob
  change Discrete.Binomial.sampleLikelihood x d ((K : ℝ) / N) ≤
    Discrete.Binomial.sampleLikelihood x d (BinomialSize.mean x / d) at hmax
  change (∏ i, Discrete4Hyper.binomialFace d (x i) ((K : ℝ) / N)) ≤
    ∏ i, Discrete4Hyper.binomialFace d (x i) (BinomialSize.mean x / d) at hmax
  rw [← face_cast] at hmax
  have hface : 0 ≤ (faceQ x d : ℝ) := by
    rw [face_cast]
    unfold Discrete4Hyper.binomialFace
    exact prod_nonneg fun i _ ↦ mul_nonneg (mul_nonneg (by positivity) (pow_nonneg hp.1 _))
      (pow_nonneg (sub_nonneg.mpr hp.2) _)
  have hbound : likelihood K N d x ≤ (faceQ x d : ℝ) / (b ^ (h * d)) := by
    calc
      _ ≤ ∏ i, Discrete4Hyper.binomialFace d (x i) ((K : ℝ) / N) * correction N d :=
        prod_le_prod₀ (fun i _ ↦ mass_nonneg _ _ _ _) (fun i _ ↦ mass_bound hK hdN.le (by omega))
      _ = (∏ i, Discrete4Hyper.binomialFace d (x i) ((K : ℝ) / N)) * correction N d ^ h := by
        rw [prod_mul_distrib, prod_const, card_univ, Fintype.card_fin]
      _ ≤ (faceQ x d : ℝ) * ((b ^ d)⁻¹) ^ h := by
        apply mul_le_mul hmax (pow_le_pow_left₀ (by unfold correction; positivity) hcorr _)
        · unfold correction
          positivity
        · exact hface
      _ = _ := by rw [inv_pow, ← pow_mul, mul_comm d h, div_eq_mul_inv]
  have hH : 0 < (H : ℝ) := hface.trans_lt (Rat.cast_lt.mpr hF)
  have hBernoulli : 1 - (↑(h * d : ℕ) : ℝ) * d / N ≤ b ^ (h * d) := by
    have H := one_add_mul_sub_le_pow (a := b) ((by norm_num : (-1 : ℝ) ≤ 0).trans hb.le)
      (h * d)
    simp only [b, sub_sub_cancel_left, mul_neg, ← mul_div_assoc, ← sub_eq_add_neg] at H
    exact H
  exact hbound.trans_lt ((div_lt_iff₀ (pow_pos hb _)).mpr
    (hSep.trans_le (mul_le_mul_of_nonneg_left hBernoulli hH.le)))

private theorem over_face_lt {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : meanQ x ≤ varianceQ x) {d : ℕ}
    (hd : d ∈ BinomialSize.feasible x) :
    (faceQ x d : ℝ) < poisson x := by
  have hV : BinomialSize.mean x ≤ BinomialSize.variance x := by
    rw [← mean_cast, ← variance_cast]
    exact_mod_cast hv
  rw [face_cast, ← poisson_exp hh x hx]
  change Discrete.Binomial.sampleLikelihood x d (BinomialSize.mean x / d) < _
  rw [← BinomialSize.exp_profile_eq_sampleLikelihood x hh (mean_pos hh hx) hd]
  exact exp_lt_exp.mpr (BinomialSize.profile_lt_poisson_of_overdispersion x hh
    (mean_pos hh hx) hV hd)

private theorem over_precision_exists {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : meanQ x ≤ varianceQ x) :
    ∃ n, faceBest x (cornerCutoff x) < poissonLower x n := by
  let S := cornerCutoff x
  have hp : (faceBest x S : ℝ) < poisson x := by
    by_cases hb : 0 < faceBest x S
    · obtain ⟨d, hd, he⟩ := faceBest_attains x hb
      rw [he]
      exact over_face_lt hh x hx hv ((feasible_iff x d).mpr (mem_filter.mp hd).2)
    · exact (Rat.cast_nonpos.mpr (le_of_not_gt hb)).trans_lt
        ((poisson_bracket hh x hx 0).1.trans_le (poisson_bracket hh x hx 0).2.1)
  obtain ⟨n, hn⟩ := poisson_lower_separates hh x hx hp
  exact ⟨n, Rat.cast_lt.mp hn⟩

private def overPrecision {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : meanQ x ≤ varianceQ x) : ℕ :=
  Nat.find (over_precision_exists hh x hx hv)

/-- Every urn at or above the fitted Poisson height has population below
this cutoff. The bounded designs use a common rational lower bound for
the Poisson face and a maximum over explicit fixed - design cutoffs. -/
@[no_expose] def poissonPopulationCutoff {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < ∑ i, x i) (hv : meanQ x ≤ varianceQ x) : ℕ :=
  let S := cornerCutoff x
  let H := poissonLower x (overPrecision hh x hx hv)
  (faceGrid x S).sup (fun d ↦ separationCutoff d (h * d) (faceQ x d) H)

private theorem compatible_swap {K N d c : ℕ} (hc : Compatible K N d c) :
    Compatible d N K c := by
  unfold Compatible at hc ⊢
  omega

/-- Outside the computable population grid every compatible urn strictly
loses to the fitted Poisson likelihood, including at equidispersion. -/
theorem poisson_cutoff {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < ∑ i, x i) (hv : meanQ x ≤ varianceQ x) :
    ∀ K N k, (∀ i, Compatible K N k (x i)) → poissonPopulationCutoff hh x hx hv ≤ N →
      likelihood K N k x < poisson x := by
  intro K N k hc hcut
  let S := cornerCutoff x
  by_cases hs : S ≤ min K k
  · exact corner_loses hh x hx hv hc (hs.trans (min_le_left _ _)) (hs.trans (min_le_right _ _))
  · let H := poissonLower x (overPrecision hh x hx hv)
    have hH : faceBest x S < H := Nat.find_spec (over_precision_exists hh x hx hv)
    have htail {a d : ℕ} (hc' : ∀ i, Compatible a N d (x i)) (hdS : d < S) :
        likelihood a N d x < poisson x := by
      have hd : d ∈ BinomialSize.feasible x := fun i ↦ (hc' i).2.2.2.1
      have hmem : d ∈ faceGrid x S :=
        mem_filter.mpr ⟨mem_range.mpr hdS, (feasible_iff x d).mp hd⟩
      have H' : separationCutoff d (h * d) (faceQ x d) H ≤ N :=
        (le_sup hmem).trans hcut
      exact (fixed_tail_loses hh x hx hd ((faceBest_ge x hd hdS).trans_lt hH)
        (hc' ⟨0, hh⟩).1 H').trans_le (poisson_bracket hh x hx _).2.1
    rcases min_choice K k with hd | hd
    · rw [likelihood_swap]
      exact htail (fun i ↦ compatible_swap (hc i)) (hd ▸ lt_of_not_ge hs)
    · exact htail hc (hd ▸ lt_of_not_ge hs)

/-! ## Effective held - design offset band and tail comparisons -/

section

private theorem composition_likelihood_pos {h N k M : ℕ} {x : Fin h → ℕ}
    (hk : k ≤ N) (hm : M ∈ compositionDomain N k x) : 0 < likelihood M N k x := by
  apply Finset.prod_pos
  intro i _
  have hi := hm.2 i
  have hc : Compatible M N k (x i) := ⟨hm.1, hk, hi.1, hi.2⟩
  rw [mass_choose hc]
  have hdiff : k - x i ≤ N - M := by
    have := hi.2.2
    omega
  exact div_pos (mul_pos (Nat.cast_pos.mpr (Nat.choose_pos hi.1))
    (Nat.cast_pos.mpr (Nat.choose_pos hdiff))) (Nat.cast_pos.mpr (Nat.choose_pos hk))

private def offsetBandStart (h k : ℕ) : ℕ := (h * k) * (2 * k + 4) + 1

private theorem held_draw_population_band {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) (hS : 0 < ∑ i, x i) (hT : ∑ i, x i < h * k) :
    let p : ℝ := (↑(∑ i, x i : ℕ) : ℝ) / (↑(h * k : ℕ) : ℝ)
    ∀ N ≥ offsetBandStart h k, ∀ M ∈ compositionDomain N k x,
      IsMaxOn (fun m ↦ likelihood m N k x) (compositionDomain N k x) M →
      ⌊p * N⌋₊ - (k + 2) < M ∧ M ≤ ⌊p * N⌋₊ + (k + 2) := by
  intro p N hN M hM hMax
  have hdk : 0 < h * k := by omega
  have hk : 0 < k := Nat.pos_of_mul_pos_left hdk
  have hSr : (0 : ℝ) < ∑ i, (x i : ℝ) := by exact_mod_cast hS
  have hTr : (0 : ℝ) < ∑ i, ((k : ℝ) - x i) := by
    rw [sum_sub_distrib]
    simp only [sum_const, card_univ, Fintype.card_fin, nsmul_eq_mul, sub_pos]
    exact_mod_cast hT
  have hD : 0 < (↑(h * k : ℕ) : ℝ) := by exact_mod_cast hdk
  have hp : 0 < p := div_pos (by exact_mod_cast hS) hD
  have hp1 : p < 1 := (div_lt_one hD).mpr (by exact_mod_cast hT)
  have hNR : (2 * (k : ℝ) + 4) * (↑(h * k : ℕ) : ℝ) < N := by
    have H : (h * k) * (2 * k + 4) < N :=
      (Nat.lt_succ_self _).trans_le hN
    push_cast at H ⊢
    exact_mod_cast ((mul_comm (h * k) (2 * k + 4)).symm ▸ H)
  have hNpos : (0 : ℝ) ≤ N := Nat.cast_nonneg _
  have hpLo : (1 : ℝ) / (↑(h * k : ℕ) : ℝ) ≤ p :=
    div_le_div_of_nonneg_right (by exact_mod_cast hS) hD.le
  have hpHi : (1 : ℝ) / (↑(h * k : ℕ) : ℝ) ≤ 1 - p := by
    calc
      _ ≤ ((↑(h * k : ℕ) : ℝ) - (↑(∑ i, x i : ℕ) : ℝ)) / (↑(h * k : ℕ) : ℝ) := by
        apply div_le_div_of_nonneg_right _ hD.le
        rw [le_sub_iff_add_le']
        exact_mod_cast Nat.succ_le_of_lt hT
      _ = _ := by rw [sub_div, div_self hD.ne']
  have hlo := (lt_div_iff₀ hD).mpr hNR
  have hP' : 2 * (k : ℝ) + 4 < p * N := hlo.trans_le (by
    simpa only [one_div, div_eq_mul_inv, one_mul, mul_one, mul_comm] using
      mul_le_mul_of_nonneg_right hpLo hNpos)
  have hQ' : 2 * (k : ℝ) + 4 < (1 - p) * N := hlo.trans_le (by
    simpa only [one_div, div_eq_mul_inv, one_mul, mul_one, mul_comm] using
      mul_le_mul_of_nonneg_right hpHi hNpos)
  have hproportion :
      (∑ i, (x i : ℝ)) / ((∑ i, (x i : ℝ)) + ∑ i, ((k : ℝ) - x i)) = p := by
    simp [p, sum_sub_distrib, nsmul_eq_mul]
  let A := ⌊p * N⌋₊
  let L := A - (k + 2)
  let U := A + (k + 2)
  have hfloor : (A : ℝ) ≤ p * N := Nat.floor_le (by positivity)
  have hfloor' : p * N < (A : ℝ) + 1 := Nat.lt_floor_add_one _
  have hAk : 2 * k + 2 ≤ A := by
    have H : ((2 * k + 2 : ℕ) : ℝ) ≤ A := by
      push_cast
      linarith
    exact_mod_cast H
  have hLk : k ≤ L := by dsimp [L]; omega
  have hUk : k ≤ U := by dsimp [U]; omega
  have hLU : L ≤ U := by dsimp [L, U]; omega
  have hUN : U + k < N := by
    have H : ((U + k : ℕ) : ℝ) < N := by
      simp [U, Nat.cast_add]
      nlinarith only [hfloor, hQ']
    exact_mod_cast H
  have hkN : k ≤ N := by omega
  have hMN : M ≤ N := hM.1
  have hLn : L + k < N := by omega
  have hLbr : (L : ℝ) + 1 + k < p * N := by
    dsimp [L]
    rw [Nat.cast_sub (by omega : k + 2 ≤ A), Nat.cast_add, Nat.cast_ofNat]
    linarith
  have hUbr : p * N + k < (U : ℝ) := by
    simp only [U, Nat.cast_add, Nat.cast_ofNat]
    linarith
  have hlow : 1 < compositionRatio L N k x :=
    (Base7bHyperResidue.held_draw_ratio_brackets x hx hLk hLn hSr hTr).1 (by rwa [hproportion])
  have hhigh : compositionRatio U N k x < 1 :=
    (Base7bHyperResidue.held_draw_ratio_brackets x hx hUk hUN hSr hTr).2 (by rwa [hproportion])
  have feasible (m : ℕ) (hm : k ≤ m) (hN : m + k ≤ N) : m ∈ compositionDomain N k x :=
    ⟨by omega, fun i ↦ ⟨(hx i).trans hm, hx i, by omega⟩⟩
  have hLD := feasible L hLk (by omega)
  have hLD' := feasible (L + 1) (by omega) (by omega)
  have hUD := feasible U hUk (by omega)
  have hUD' := feasible (U + 1) (by omega) (by omega)
  constructor
  · by_contra! hm
    have hD : M + 1 ∈ compositionDomain N k x := by
      refine ⟨by omega, fun i ↦ ?_⟩
      have H := hM.2 i
      omega
    have hR : 1 < compositionRatio M N k x := by
      rcases hm.lt_or_eq with h | rfl
      · exact hlow.trans (composition_ratio_strict hh hk h hM hD hLD hLD')
      · exact hlow
    have hle := hMax hD
    change likelihood (M + 1) N k x ≤ likelihood M N k x at hle
    rw [composition_adjacent hkN hM hD] at hle
    exact (not_le_of_gt (lt_mul_of_one_lt_right (composition_likelihood_pos hkN hM) hR)) hle
  · by_contra! hm
    let J := M - 1
    have hJ : J + 1 = M := by dsimp [J]; omega
    have hUJ : U ≤ J := by dsimp [J]; omega
    have hD : J ∈ compositionDomain N k x := by
      refine ⟨by omega, fun i ↦ ?_⟩
      have H := hx i
      have H' := (hM.2 i).2.2
      omega
    have hD' : J + 1 ∈ compositionDomain N k x := hJ.symm ▸ hM
    have hR : compositionRatio J N k x < 1 := by
      rcases hUJ.lt_or_eq with h | he
      · exact (composition_ratio_strict hh hk h hUD hUD' hD hD').trans hhigh
      · rwa [← he]
    have hle := hMax hD
    change likelihood J N k x ≤ likelihood M N k x at hle
    rw [← hJ, composition_adjacent hkN hD hD'] at hle
    exact (not_le_of_gt (mul_lt_of_lt_one_right (composition_likelihood_pos hkN hD) hR)) hle

end

section

open Polynomial

private def fallingRows (a b : ℤ) (d c : ℕ) : List (ℤ × ℤ) :=
  (List.range c).map fun (j : ℕ) ↦ (a, b - (d : ℤ) * (j : ℤ))

private def numeratorRows {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (e : ℤ) : List (ℤ × ℤ) :=
  let d := h * k
  (List.ofFn fun i ↦ fallingRows (total x) e d (x i) ++
    fallingRows ((d : ℤ) - total x) (-e) d (k - x i)).flatten

private def denominatorRows (h k : ℕ) : List (ℤ × ℤ) :=
  (List.replicate h (fallingRows (h * k : ℕ) 0 (h * k) k)).flatten

private noncomputable def affineProduct (rows : List (ℤ × ℤ)) : ℤ[X] :=
  (rows.map fun t ↦ C t.1 * X + C t.2).prod

private def affineMagnitude (rows : List (ℤ × ℤ)) : ℕ :=
  (rows.map fun t ↦ t.1.natAbs + t.2.natAbs).prod

private theorem affine_coeff_bound (rows : List (ℤ × ℤ)) (j : ℕ) :
    |(affineProduct rows).coeff j| ≤ (affineMagnitude rows : ℤ) := by
  induction rows generalizing j with
  | nil =>
    simp only [affineProduct, List.map_nil, List.prod_nil, coeff_one, affineMagnitude, Nat.cast_one]
    split <;> norm_num
  | cons t rows ih =>
    let p := affineProduct rows
    let B : ℤ := affineMagnitude rows
    have hB : 0 ≤ B := Nat.cast_nonneg _
    have he : affineProduct (t :: rows) = (C t.1 * p) * X + C t.2 * p := by
      simp only [affineProduct, List.map_cons, List.prod_cons, p]
      ring
    have hmag : (affineMagnitude (t :: rows) : ℤ) = (|t.1|+|t.2|) * B := by
      simp only [affineMagnitude, List.map_cons, List.prod_cons, Nat.cast_mul, Nat.cast_add,
        Int.natCast_natAbs, B]
    rw [he, hmag, coeff_add]
    cases j with
    | zero =>
      rw [coeff_mul_X_zero, zero_add, coeff_C_mul, abs_mul]
      exact (mul_le_mul_of_nonneg_left (ih 0) (abs_nonneg _)).trans
        (mul_le_mul_of_nonneg_right (le_add_of_nonneg_left (abs_nonneg _)) hB)
    | succ j =>
      rw [coeff_mul_X, coeff_C_mul, coeff_C_mul, add_mul]
      exact (abs_add_le _ _).trans (add_le_add
        (by rw [abs_mul]; exact mul_le_mul_of_nonneg_left (ih j) (abs_nonneg _))
        (by rw [abs_mul]; exact mul_le_mul_of_nonneg_left (ih (j + 1)) (abs_nonneg _)))

private def chooseProduct {h : ℕ} (x : Fin h → ℕ) (k : ℕ) : ℕ := ∏ i, k.choose (x i)

private noncomputable def rayPolynomial {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (e : ℤ) : ℤ[X] :=
  C (↑((faceQ x k).den * chooseProduct x k : ℕ) : ℤ) * affineProduct (numeratorRows x k e) -
    C (faceQ x k).num * affineProduct (denominatorRows h k)

private def coefficientBound {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (e : ℤ) : ℕ :=
  (faceQ x k).den * chooseProduct x k * affineMagnitude (numeratorRows x k e) +
    (faceQ x k).num.natAbs * affineMagnitude (denominatorRows h k)

private theorem ray_coeff_bound {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (e : ℤ) (j : ℕ) :
    |(rayPolynomial x k e).coeff j| ≤ (coefficientBound x k e : ℤ) := by
  simp only [rayPolynomial, coeff_sub, coeff_C_mul, coefficientBound, Nat.cast_add,
    Nat.cast_mul, Int.natCast_natAbs]
  refine (abs_sub _ _).trans (add_le_add ?_ ?_)
  · rw [abs_mul, abs_of_nonneg (by positivity : (0 : ℤ) ≤ _)]
    exact mul_le_mul_of_nonneg_left (affine_coeff_bound _ _) (by positivity)
  · rw [abs_mul]
    exact mul_le_mul_of_nonneg_left (affine_coeff_bound _ _) (abs_nonneg _)

private theorem eval_affineProduct (rows : List (ℤ × ℤ)) (n : ℤ) :
    (affineProduct rows).eval n = (rows.map fun t ↦ t.1 * n + t.2).prod := by
  induction rows with
  | nil => simp [affineProduct]
  | cons r rows ih =>
    simp only [affineProduct, List.map_cons, List.prod_cons, eval_mul, eval_add,
      eval_C, eval_X] at ih ⊢
    rw [ih]

private theorem eval_fallingRows {a b : ℤ} {d N M c : ℕ}
    (hm : a * N + b = (d : ℤ) * M) (hc : c ≤ M) :
    (affineProduct (fallingRows a b d c)).eval (N : ℤ) =
      (d : ℤ) ^ c * (M.descFactorial c : ℤ) := by
  rw [eval_affineProduct]
  simp only [fallingRows, List.map_map]
  rw [← List.prod_toFinset _ (List.nodup_range (n := c)), List.toFinset_range,
    Nat.descFactorial_eq_prod_range, Nat.cast_prod]
  have H (j : ℕ) (hj : j ∈ Finset.range c) :
      a * (N : ℤ) + (b - (d : ℤ) * j) = (d : ℤ) * ((M - j : ℕ) : ℤ) := by
    rw [Nat.cast_sub ((mem_range.mp hj).le.trans hc), mul_sub]
    linear_combination hm
  change (∏ j ∈ range c, (a * (N : ℤ) + (b - (d : ℤ) * j))) = _
  rw [prod_congr rfl H, prod_mul_distrib, prod_const, card_range]

private theorem polynomial_affine_append (a b : List (ℤ × ℤ)) :
    affineProduct (a ++ b) = affineProduct a * affineProduct b := by
  simp [affineProduct, List.prod_append]

private theorem polynomial_affine_ofFn {h : ℕ} (a : Fin h → List (ℤ × ℤ)) :
    affineProduct (List.ofFn a).flatten = ∏ i, affineProduct (a i) := by
  simp only [affineProduct, List.map_flatten, List.prod_flatten, List.map_ofFn, List.prod_ofFn,
    Function.comp_apply]

private theorem ray_eval {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) {k N M : ℕ} {e : ℤ}
    (hk : 0 < k) (hm : ((h * k : ℕ) : ℤ) * M = (total x : ℤ) * N + e)
    (hc : ∀ i, Compatible M N k (x i)) :
    ∃ D : ℝ, 0 < D ∧ ((Polynomial.eval (R := ℤ) (N : ℤ) (rayPolynomial x k e)) : ℝ) =
      (likelihood M N k x - (faceQ x k : ℝ)) * D := by
  let d := h * k
  let F := faceQ x k
  have hMN := (hc ⟨0, hh⟩).1
  have hkN := (hc ⟨0, hh⟩).2.1
  have hreserve : ((d : ℤ) - (total x : ℤ)) * N + -e = (d : ℤ) * (N - M : ℕ) := by
    rw [Nat.cast_sub hMN]
    change (d : ℤ) * M = _ at hm
    linear_combination hm
  have hnum : (affineProduct (numeratorRows x k e)).eval (N : ℤ) =
      ((d : ℤ) ^ k) ^ h * ∏ i, (M.descFactorial (x i) : ℤ) * (N - M).descFactorial (k - x i) := by
    rw [numeratorRows, polynomial_affine_ofFn, eval_prod]
    calc
      _ = ∏ i, (d : ℤ) ^ k * ((M.descFactorial (x i) : ℤ) * (N - M).descFactorial (k - x i)) := by
        apply prod_congr rfl
        intro i _
        have hi := hc i
        have hf : k - x i ≤ N - M := by unfold Compatible at hi; omega
        rw [polynomial_affine_append, eval_mul, eval_fallingRows hm.symm hi.2.2.1,
          eval_fallingRows hreserve hf]
        have H : (d : ℤ) ^ (x i) * (d : ℤ) ^ (k - x i) = (d : ℤ) ^ k := by
          rw [← pow_add, Nat.add_sub_of_le hi.2.2.2.1]
        linear_combination ((M.descFactorial (x i) : ℤ) * (N - M).descFactorial (k - x i)) * H
      _ = _ := by rw [prod_mul_distrib, prod_const, card_univ, Fintype.card_fin]
  have hden : (affineProduct (denominatorRows h k)).eval (N : ℤ) =
      ((d : ℤ) ^ k) ^ h * (N.descFactorial k : ℤ) ^ h := by
    rw [denominatorRows, ← List.ofFn_const, polynomial_affine_ofFn, eval_prod]
    have he : (affineProduct (fallingRows (d : ℤ) 0 d k)).eval (N : ℤ) =
        (d : ℤ) ^ k * (N.descFactorial k : ℤ) :=
      eval_fallingRows (a := (d : ℤ)) (b := 0) (d := d) (N := N) (M := N) (by ring) hkN
    change (∏ _ : Fin h, (affineProduct (fallingRows (d : ℤ) 0 d k)).eval (N : ℤ)) = _
    simp only [he, prod_const, card_univ, Fintype.card_fin, mul_pow]
  have hL : likelihood M N k x =
      (chooseProduct x k : ℝ) *
        (∏ i, (M.descFactorial (x i) : ℝ) * (N - M).descFactorial (k - x i)) /
          (N.descFactorial k : ℝ) ^ h := by
    unfold likelihood chooseProduct
    simp_rw [mass_falling hMN hkN (hc _).2.2.2.1, mul_assoc]
    rw [prod_div_distrib, prod_mul_distrib, prod_const, card_univ, Fintype.card_fin, Nat.cast_prod]
  have hd : 0 < (d : ℝ) := Nat.cast_pos.mpr (Nat.mul_pos hh hk)
  have hNDF : 0 < (N.descFactorial k : ℝ) := Nat.cast_pos.mpr (Nat.descFactorial_pos.mpr hkN)
  have hF : (F : ℝ) = (F.num : ℝ) / (F.den : ℝ) := by
    exact_mod_cast F.num_div_den.symm
  have hFden : 0 < (F.den : ℝ) := Nat.cast_pos.mpr F.pos
  refine ⟨(F.den : ℝ) * ((d : ℝ) ^ k) ^ h * (N.descFactorial k : ℝ) ^ h, by positivity, ?_⟩
  rw [rayPolynomial, eval_sub, eval_mul, eval_mul, eval_C, eval_C, hnum, hden, hL]
  change _ = (_ - (F : ℝ)) * _
  rw [hF]
  push_cast
  field_simp
  ring

end

section

open Polynomial

private theorem integer_polynomial_tail (p : ℤ[X]) (M : ℕ)
    (hM : ∀ j, |p.coeff j| ≤ (M : ℤ)) {n m : ℕ}
    (hn : M + 2 ≤ n) (hm : M + 2 ≤ m) :
    (0 < p.eval (n : ℤ) ↔ 0 < p.eval (m : ℤ)) ∧
      (p.eval (n : ℤ) = 0 ↔ p.eval (m : ℤ) = 0) := by
  by_cases hp : p = 0
  · simp [hp]
  let P := p.map (Int.castRingHom ℝ)
  have hinj : Function.Injective (Int.castRingHom ℝ) := Int.cast_injective
  have hP : P ≠ 0 := (Polynomial.map_ne_zero_iff hinj).mpr hp
  have hcoeff : P.leadingCoeff = (p.leadingCoeff : ℝ) :=
    Polynomial.leadingCoeff_map_of_injective hinj p
  have hcoeffBound (j : ℕ) : ‖P.coeff j‖₊ ≤ (M : ℝ≥0) := by
    change ‖P.coeff j‖ ≤ (M : ℝ)
    rw [Real.norm_eq_abs, coeff_map]
    change |(p.coeff j : ℝ)| ≤ (M : ℝ)
    exact_mod_cast hM j
  have hlead : (1 : ℝ≥0) ≤ ‖P.leadingCoeff‖₊ := by
    change (1 : ℝ) ≤ ‖P.leadingCoeff‖
    rw [Real.norm_eq_abs, hcoeff]
    have hp₀ : (1 : ℤ) ≤ |p.leadingCoeff| := by
      have hp₁ := abs_pos.mpr (leadingCoeff_ne_zero.mpr hp)
      omega
    exact_mod_cast hp₀
  have hcb : (P.cauchyBound : ℝ) ≤ (M : ℝ) + 1 := by
    change P.cauchyBound ≤ (M : ℝ≥0) + 1
    unfold Polynomial.cauchyBound
    refine add_le_add_left ?_ (1 : ℝ≥0)
    calc
      _ ≤ (M : ℝ≥0) / ‖P.leadingCoeff‖₊ :=
        div_le_div_of_nonneg_right (Finset.sup_le_iff.mpr fun j _ ↦ hcoeffBound j) (by positivity)
      _ ≤ _ := div_le_self (by positivity) hlead
  have hroot (N : ℕ) (hN : M + 2 ≤ N) (y : ℝ) (hy : P.IsRoot y) : y < (N : ℝ) := by
    have H : ‖y‖ < (P.cauchyBound : ℝ) := hy.norm_lt_cauchyBound hP
    have hN' : (M : ℝ) + 1 < (N : ℝ) := by exact_mod_cast (show M + 1 < N by omega)
    exact (le_abs_self y).trans_lt ((by simpa only [Real.norm_eq_abs] using H : |y| < _)
      |>.trans_le hcb |>.trans hN')
  have hev (N : ℕ) : P.eval (N : ℝ) = ((Polynomial.eval (R := ℤ) (N : ℤ) p) : ℝ) := by
    change P.eval (N : ℝ) = Int.castRingHom ℝ (p.eval (N : ℤ))
    simpa only [map_natCast, P] using (eval_map_apply (p := p) (f := Int.castRingHom ℝ) (N : ℤ))
  rcases lt_or_gt_of_ne (leadingCoeff_ne_zero.mpr hp) with hneg | hpos
  · have h (N : ℕ) (hN : M + 2 ≤ N) : p.eval (N : ℤ) < 0 := by
      have H : P.eval (N : ℝ) < 0 := eval_lt_zero_of_roots_lt_of_leadingCoeff_nonpos
        (hroot N hN) (by rw [hcoeff]; exact_mod_cast hneg.le)
      rw [hev] at H
      exact_mod_cast H
    simp [(h n hn).not_gt, (h m hm).not_gt, (h n hn).ne, (h m hm).ne]
  · have h (N : ℕ) (hN : M + 2 ≤ N) : 0 < p.eval (N : ℤ) := by
      have H : 0 < P.eval (N : ℝ) := zero_lt_eval_of_roots_lt_of_leadingCoeff_nonneg
        (hroot N hN) (by rw [hcoeff]; exact_mod_cast hpos.le)
      rw [hev] at H
      exact_mod_cast H
    simp [h n hn, h m hm, (h n hn).ne', (h m hm).ne']

private theorem ray_comparison {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) {k N M N' M' : ℕ}
    {e : ℤ} (hk : 0 < k)
    (hN : coefficientBound x k e + 2 ≤ N) (hN' : coefficientBound x k e + 2 ≤ N')
    (hc : ∀ i, Compatible M N k (x i)) (hc' : ∀ i, Compatible M' N' k (x i))
    (hr : ((h * k : ℕ) : ℤ) * M = (total x : ℤ) * N + e)
    (hr' : ((h * k : ℕ) : ℤ) * M' = (total x : ℤ) * N' + e) :
    ((faceQ x k : ℝ) < likelihood M N k x ↔ (faceQ x k : ℝ) < likelihood M' N' k x) ∧
      (likelihood M N k x = (faceQ x k : ℝ) ↔ likelihood M' N' k x = (faceQ x k : ℝ)) := by
  obtain ⟨d, hd, he⟩ := ray_eval hh x hk hr hc
  obtain ⟨d', hd', he'⟩ := ray_eval hh x hk hr' hc'
  have H := integer_polynomial_tail (rayPolynomial x k e) (coefficientBound x k e)
    (ray_coeff_bound x k e) hN hN'
  have hp (n : ℕ) : 0 < (rayPolynomial x k e).eval (n : ℤ) ↔
      0 < ((Polynomial.eval (R := ℤ) (n : ℤ) (rayPolynomial x k e)) : ℝ) := by norm_cast
  have hz (n : ℕ) : (rayPolynomial x k e).eval (n : ℤ) = 0 ↔
      ((Polynomial.eval (R := ℤ) (n : ℤ) (rayPolynomial x k e)) : ℝ) = 0 := by norm_cast
  have H' := H.2
  have H := H.1
  rw [hp N, hp N', he, he', mul_pos_iff_of_pos_right hd, mul_pos_iff_of_pos_right hd', sub_pos,
    sub_pos] at H
  refine ⟨H, ?_⟩
  rw [hz N, hz N', he, he', mul_eq_zero, mul_eq_zero, or_iff_left hd.ne',
    or_iff_left hd'.ne', sub_eq_zero, sub_eq_zero] at H'
  exact H'

end

private def offsets (h k : ℕ) : Finset ℤ :=
  Finset.Icc (-((h * k * (k + 3) : ℕ) : ℤ)) ((h * k * (k + 3) : ℕ) : ℤ)

private theorem offset_of_composition_winner {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    {k N M : ℕ} (hx : ∀ i, x i ≤ k) (hS : 0 < total x) (hT : total x < h * k)
    (hN : offsetBandStart h k ≤ N) (hM : M ∈ compositionDomain N k x)
    (hmax : IsMaxOn (fun j ↦ likelihood j N k x) (compositionDomain N k x) M) :
    ∃ e ∈ offsets h k, ((h * k : ℕ) : ℤ) * M = (total x : ℤ) * N + e := by
  let d := h * k
  let p := (total x : ℝ) / (d : ℝ)
  let A := ⌊p * N⌋₊
  obtain ⟨hlo, hhi⟩ := held_draw_population_band hh k x hx hS hT N hN M hM hmax
  change A - (k + 2) < M at hlo
  change M ≤ A + (k + 2) at hhi
  have hA₀ : (A : ℝ) ≤ p * N := Nat.floor_le (by dsimp [p]; positivity)
  have hA₁ : p * N < (A : ℝ) + 1 := Nat.lt_floor_add_one _
  have hmL : (A : ℝ) - ((k : ℝ) + 2) ≤ M := by
    by_cases he : k + 2 ≤ A
    · have H : ((A - (k + 2) : ℕ) : ℝ) ≤ M := by exact_mod_cast hlo.le
      rw [Nat.cast_sub he, Nat.cast_add, Nat.cast_ofNat] at H
      exact H
    · have H : (A : ℝ) ≤ k + 2 := by exact_mod_cast Nat.le_of_not_ge he
      linarith [Nat.cast_nonneg (α := ℝ) M]
  have hmU : (M : ℝ) ≤ (A : ℝ) + (k + 2) := by exact_mod_cast hhi
  let e : ℤ := (d : ℤ) * M - (total x : ℤ) * N
  have hd : 0 < (d : ℝ) := by exact_mod_cast (show 0 < d by dsimp [d]; omega)
  have hpd : p * (d : ℝ) = total x := div_mul_cancel₀ _ hd.ne'
  have he : (e : ℝ) = (d : ℝ) * ((M : ℝ) - p * N) := by
    push_cast [e]
    linear_combination (N : ℝ) * hpd
  have hwidth : -((d : ℝ) * (k + 3)) ≤ (e : ℝ) ∧ (e : ℝ) ≤ (d : ℝ) * (k + 3) := by
    rw [he, ← mul_neg]
    exact ⟨mul_le_mul_of_nonneg_left (by linarith) hd.le,
      mul_le_mul_of_nonneg_left (by linarith) hd.le⟩
  refine ⟨e, Finset.mem_Icc.mpr ⟨?_, ?_⟩, ?_⟩
  · exact_mod_cast hwidth.1
  · exact_mod_cast hwidth.2
  · dsimp [e, d]
    omega

private def tailStart {h : ℕ} (x : Fin h → ℕ) (k : ℕ) : ℕ :=
  max (offsetBandStart h k) ((offsets h k).sup fun e ↦
    max (coefficientBound x k e + 2) (h * k * k + e.natAbs + 1))

private def residueRows {h : ℕ} (x : Fin h → ℕ) (k : ℕ) : Finset (ℤ × ℕ) :=
  ((offsets h k).product (range (h * k))).filter
    fun t ↦ ((h * k : ℕ) : ℤ) ∣ (total x : ℤ) * (t.2 : ℤ) + t.1

private def residuePoint {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (t : ℤ × ℕ) : ℕ × ℕ :=
  let d := h * k
  let N := d * tailStart x k + t.2
  ((((total x : ℤ) * (N : ℤ) + t.1) / (d : ℤ)).toNat, N)

private theorem tailStart_bounds {h : ℕ} {x : Fin h → ℕ} {k : ℕ} {e : ℤ}
    (he : e ∈ offsets h k) :
    coefficientBound x k e + 2 ≤ tailStart x k ∧ h * k * k + e.natAbs + 1 ≤ tailStart x k := by
  have H : max (coefficientBound x k e + 2) (h * k * k + e.natAbs + 1) ≤ tailStart x k :=
    (le_sup (f := fun z : ℤ ↦ max (coefficientBound x k z + 2) (h * k * k + z.natAbs + 1)) he).trans
      (le_max_right _ _)
  exact ⟨(le_max_left _ _).trans H, (le_max_right _ _).trans H⟩

private theorem residuePoint_spec {h : ℕ} {x : Fin h → ℕ} {k : ℕ}
    (hx : ∀ i, x i ≤ k) (hA : 0 < total x) (hAd : total x < h * k)
    {t : ℤ × ℕ} (ht : t ∈ residueRows x k) :
    let v := residuePoint x k t
    tailStart x k ≤ v.2 ∧
      ((h * k : ℕ) : ℤ) * (v.1 : ℤ) = (total x : ℤ) * (v.2 : ℤ) + t.1 ∧
      ∀ i, Compatible v.1 v.2 k (x i) := by
  intro v
  let d := h * k
  let A := total x
  let b := tailStart x k
  let N := d * b + t.2
  let R := (A : ℤ) * (N : ℤ) + t.1
  have hd : 0 < d := by dsimp [d]; omega
  have hN : b ≤ N := by
    exact (by simpa using Nat.mul_le_mul_right b hd : b ≤ d * b).trans (Nat.le_add_right _ _)
  obtain ⟨ht₁, ht₂⟩ := mem_filter.mp ht
  have he := (tailStart_bounds (x := x) (mem_product.mp ht₁).1).2
  have hreserve : d * k + t.1.natAbs + 1 ≤ N := he.trans hN
  have hRdiv : (d : ℤ) ∣ R := by
    obtain ⟨q, hq⟩ := ht₂
    refine ⟨(A : ℤ) * (b : ℤ) + q, ?_⟩
    dsimp only [R, N]
    push_cast
    exact (show (A : ℤ) * ((d : ℤ) * b + t.2) + t.1 =
        d * ((A : ℤ) * b + q) by
      change (A : ℤ) * t.2 + t.1 = d * q at hq
      linear_combination hq)
  have hR : (d : ℤ) * k ≤ R := by
    have HA : (1 : ℤ) ≤ A := by exact_mod_cast hA
    have H := mul_le_mul_of_nonneg_right HA (Int.natCast_nonneg N)
    have HR : (d : ℤ) * k+|t.1|+1 ≤ N := by
      rw [← Int.natCast_natAbs]
      exact_mod_cast hreserve
    simp only [one_mul] at H
    exact (show (d : ℤ) * k ≤ (A : ℤ) * N + t.1 by
      linarith only [H, HR, neg_le_abs t.1])
  have hGap : (d : ℤ) * k ≤ (d : ℤ) * N - R := by
    have HA : (A : ℤ) + 1 ≤ d := by exact_mod_cast Nat.succ_le_of_lt hAd
    have H := mul_le_mul_of_nonneg_right HA (Int.natCast_nonneg N)
    have HR : (d : ℤ) * k+|t.1|+1 ≤ N := by
      rw [← Int.natCast_natAbs]
      exact_mod_cast hreserve
    dsimp only [R]
    nlinarith only [H, HR, le_abs_self t.1]
  have hRnon : 0 ≤ R := (by positivity : 0 ≤ (d : ℤ) * k).trans hR
  have hrel : (d : ℤ) * (v.1 : ℤ) = R := by
    change (d : ℤ) * (((R / (d : ℤ)).toNat : ℕ) : ℤ) = R
    rw [Int.toNat_of_nonneg (Int.ediv_nonneg hRnon (Int.natCast_nonneg d))]
    exact Int.mul_ediv_cancel_of_dvd hRdiv
  have hd' : 0 < (d : ℤ) := by exact_mod_cast hd
  have hkM : k ≤ v.1 := by
    rw [← hrel] at hR
    exact_mod_cast (le_of_mul_le_mul_left hR hd')
  have hkN : v.1 + k ≤ N := by
    rw [← hrel] at hGap
    have H : (d : ℤ) * ((v.1 : ℤ) + k) ≤ (d : ℤ) * N := by
      rw [mul_add]
      linarith only [hGap]
    exact_mod_cast (le_of_mul_le_mul_left H hd')
  change v.1 + k ≤ v.2 at hkN
  exact ⟨hN, hrel, fun i ↦ ⟨by omega, by omega, (hx i).trans hkM, hx i, by omega⟩⟩

private theorem choose_residue {h : ℕ} (x : Fin h → ℕ) {k M N : ℕ} {e : ℤ}
    (hd : 0 < h * k) (he : e ∈ offsets h k)
    (hr : ((h * k : ℕ) : ℤ) * (M : ℤ) = (total x : ℤ) * (N : ℤ) + e) :
    (e, N % (h * k)) ∈ residueRows x k := by
  refine mem_filter.mpr ⟨mem_product.mpr ⟨he, mem_range.mpr (Nat.mod_lt _ hd)⟩, ?_⟩
  let d := h * k
  refine ⟨(M : ℤ) - (total x : ℤ) * (N / d : ℕ), ?_⟩
  have H : ((N % d : ℕ) : ℤ) + (d : ℤ) * (N / d : ℕ) = N := by exact_mod_cast Nat.mod_add_div N d
  change (total x : ℤ) * ((N % d : ℕ) : ℤ) + e = (d : ℤ) * _
  change (d : ℤ) * (M : ℤ) = (total x : ℤ) * (N : ℤ) + e at hr
  linear_combination (total x : ℤ) * H - hr

private theorem tail_row_comparison {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    {k M N : ℕ} (hx : ∀ i, x i ≤ k) (hA : 0 < total x) (hAd : total x < h * k)
    (hN : tailStart x k ≤ N) (hc : ∀ i, Compatible M N k (x i))
    {t : ℤ × ℕ} (ht : t ∈ residueRows x k)
    (hrel : ((h * k : ℕ) : ℤ) * (M : ℤ) = (total x : ℤ) * (N : ℤ) + t.1) :
    let w := residuePoint x k t
    ((faceQ x k : ℝ) < likelihood M N k x ↔ (faceQ x k : ℝ) < likelihood w.1 w.2 k x) ∧
    (likelihood M N k x = (faceQ x k : ℝ) ↔ likelihood w.1 w.2 k x = (faceQ x k : ℝ)) := by
  intro w
  obtain ⟨hBw, hr, hw⟩ := residuePoint_spec hx hA hAd ht
  have H := (tailStart_bounds (x := x) (mem_product.mp (mem_filter.mp ht).1).1).1
  exact ray_comparison hh x (Nat.pos_of_mul_pos_left (hA.trans hAd))
    (H.trans hN) (H.trans hBw) hc hw hrel hr

/-! ## Rational slice output and finite Poisson grid -/

abbrev Urn := ℕ × ℕ × ℕ

def domain {h : ℕ} (x : Fin h → ℕ) : Set Urn :=
  {p | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}

noncomputable def height {h : ℕ} (x : Fin h → ℕ) (p : Urn) : ℝ := likelihood p.1 p.2.1 p.2.2 x

private instance (K N k c : ℕ) : Decidable (Compatible K N k c) := by
  unfold Compatible
  infer_instance

private def heightQ {h : ℕ} (x : Fin h → ℕ) (p : Urn) : ℚ :=
  ∏ i, (p.1.choose (x i) : ℚ) * (p.2.1 - p.1).choose (p.2.2 - x i) / p.2.1.choose p.2.2

private theorem height_cast {h : ℕ} (x : Fin h → ℕ) {p : Urn} (hp : p ∈ domain x) :
    (heightQ x p : ℝ) = height x p := by
  unfold heightQ height likelihood
  simp only [Rat.cast_prod, Rat.cast_div, Rat.cast_mul, Rat.cast_natCast, mass_choose (hp _)]

private def gridHeight {α : Type} (s : Finset α) (f : α → ℚ) : ℚ := s.fold max 0 f

private theorem gridHeight_ge {α : Type} {s : Finset α} {f : α → ℚ} {v : α} (hv : v ∈ s) :
    f v ≤ gridHeight s f :=
  (le_fold_max _).mpr (Or.inr ⟨v, hv, le_rfl⟩)

private theorem gridHeight_attains {α : Type} {s : Finset α} {f : α → ℚ}
    (h : 0 < gridHeight s f) :
    ∃ v ∈ s, gridHeight s f = f v := by
  rcases (le_fold_max _).mp (le_rfl : gridHeight s f ≤ gridHeight s f) with hp | ⟨v, hv, he⟩
  · exact (not_lt_of_ge hp h).elim
  · exact ⟨v, hv, he.antisymm (gridHeight_ge hv)⟩

private def heldGrid {h : ℕ} (x : Fin h → ℕ) (k C : ℕ) : Finset (ℕ × ℕ) :=
  ((range C).product (range C)).filter fun p ↦ ∀ i, Compatible p.1 p.2 k (x i)

private def inSlice {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (p : ℕ × ℕ) : Prop :=
  ∀ i, Compatible p.1 p.2 k (x i)

private theorem mem_heldGrid {h : ℕ} (hh : 0 < h) {x : Fin h → ℕ} {k C : ℕ} {p : ℕ × ℕ} :
    p ∈ heldGrid x k C ↔ inSlice x k p ∧ p.2 < C := by
  constructor
  · intro hp
    obtain ⟨hp, hc⟩ := mem_filter.mp hp
    exact ⟨hc, mem_range.mp (mem_product.mp hp).2⟩
  · rintro ⟨hc, hN⟩
    exact mem_filter.mpr ⟨mem_product.mpr ⟨mem_range.mpr ((hc ⟨0, hh⟩).1.trans_lt hN),
      mem_range.mpr hN⟩, hc⟩

private def sliceHeightQ {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (p : ℕ × ℕ) : ℚ :=
  heightQ x (p.1, p.2, k)

private theorem slice_height_cast {h : ℕ} {x : Fin h → ℕ} {k : ℕ} {p : ℕ × ℕ}
    (hp : inSlice x k p) :
    (sliceHeightQ x k p : ℝ) = likelihood p.1 p.2 k x :=
  height_cast x hp

private theorem face_nonneg {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < total x) {k : ℕ} (hk : k ∈ BinomialSize.feasible x) : 0 ≤ faceQ x k := by
  have hp := (fixed_size_profile x hh (mean_pos hh hX) hk).1
  apply (Rat.cast_nonneg (K := ℝ)).mp
  rw [face_cast]
  exact prod_nonneg fun i _ ↦ mul_nonneg (mul_nonneg (by positivity) (pow_nonneg hp.1 _))
    (pow_nonneg (sub_nonneg.mpr hp.2) _)

private theorem face_reachable {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) {k : ℕ} (hk : k ∈ BinomialSize.feasible x)
    {B : ℝ} (hB : ∀ v, inSlice x k v → likelihood v.1 v.2 k x ≤ B) :
    (faceQ x k : ℝ) ≤ B := by
  obtain ⟨A, N, _, hc, _, ht⟩ := Discrete4Hyper.held_draw_reaches_binomial_face x k hk
    (fixed_size_profile x hh (mean_pos hh hx) hk).1
  rw [face_cast]
  exact le_of_tendsto' ht (fun t ↦ hB (A t, N t) (hc t))

private theorem composition_best {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    {k M N : ℕ} (hc : inSlice x k (M, N)) :
    ∃ v, inSlice x k (v, N) ∧
      IsMaxOn (fun m ↦ likelihood m N k x) (compositionDomain N k x) v ∧
      likelihood M N k x ≤ likelihood v N k x := by
  let G := (range (N + 1)).filter fun m ↦ ∀ i, Compatible m N k (x i)
  have hMN := (hc ⟨0, hh⟩).1
  have hkN := (hc ⟨0, hh⟩).2.1
  have hm (v : ℕ) : v ∈ G ↔ v ∈ compositionDomain N k x := by
    simp only [G, mem_filter, mem_range, compositionDomain, Set.mem_ofPred_eq]
    constructor
    · rintro ⟨hv, h⟩
      exact ⟨by omega, fun i ↦ (h i).2.2⟩
    · rintro ⟨hv, h⟩
      exact ⟨by omega, fun i ↦ ⟨hv, hkN, h i⟩⟩
  have hM : M ∈ G := mem_filter.mpr ⟨mem_range.mpr (by omega), hc⟩
  obtain ⟨v, hv, hmax⟩ := exists_max_image G (fun m ↦ likelihood m N k x) ⟨M, hM⟩
  exact ⟨v, (mem_filter.mp hv).2, (fun _ ha ↦ hmax _ ((hm _).mpr ha)), hmax _ hM⟩

/-- A rational slice supremum, its attaining prefix points, and the
offsets attaining it for compatible populations at or beyond the start. -/
structure SliceResult where
  value : ℚ
  points : Finset (ℕ × ℕ)
  start : ℕ
  equalOffsets : Finset ℤ

private def SliceResult.contains {h : ℕ} (x : Fin h → ℕ) (k : ℕ) (r : SliceResult)
    (v : ℕ × ℕ) : Prop :=
  v ∈ r.points ∨ (r.start ≤ v.2 ∧ ∃ e ∈ r.equalOffsets,
    ((h * k : ℕ) : ℤ) * (v.1 : ℤ) = (total x : ℤ) * (v.2 : ℤ) + e)

private def sliceResult {h : ℕ} (x : Fin h → ℕ) (k : ℕ) : SliceResult :=
  let f := sliceHeightQ x k
  let F := faceQ x k
  let B := tailStart x k
  let pre := heldGrid x k B
  let R := residueRows x k
  let H := gridHeight (pre ∪ R.image (residuePoint x k)) f
  if F < H then
    let C := separationCutoff k (h * k) F H
    let G := heldGrid x k C
    let T := gridHeight G f
    ⟨T, G.filter (fun p ↦ f p = T), 0, ∅⟩
  else
    ⟨F, pre.filter (fun p ↦ f p = F), B,
      (R.filter (fun t ↦ f (residuePoint x k t) = F)).image Prod.fst⟩

private theorem slice_result_spec {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) {k : ℕ}
    (hk : k ∈ BinomialSize.feasible x) (ha : 0 < total x) (had : total x < h * k) :
    let r := sliceResult x k
    (∀ p, inSlice x k p → likelihood p.1 p.2 k x ≤ (r.value : ℝ)) ∧
    (∀ B : ℝ, (∀ p, inSlice x k p → likelihood p.1 p.2 k x ≤ B) → (r.value : ℝ) ≤ B) ∧
    (∀ p, inSlice x k p → (r.contains x k p ↔ likelihood p.1 p.2 k x = (r.value : ℝ))) := by
  intro r
  let f := sliceHeightQ x k
  let F := faceQ x k
  let B := tailStart x k
  let pre := heldGrid x k B
  let R := residueRows x k
  let candidates := pre ∪ R.image (residuePoint x k)
  let H := gridHeight candidates f
  have hcompat (v : ℕ × ℕ) (hv : v ∈ candidates) : inSlice x k v := by
    rcases mem_union.mp hv with hp | hr
    · exact (mem_heldGrid hh |>.mp hp).1
    · obtain ⟨t, ht, rfl⟩ := mem_image.mp hr
      exact (residuePoint_spec hk ha had ht).2.2
  by_cases hstrict : F < H
  · let C := separationCutoff k (h * k) F H
    let G := heldGrid x k C
    let T := gridHeight G f
    have hr : r = ⟨T, G.filter (fun p ↦ f p = T), 0, ∅⟩ := by
      dsimp only [r, sliceResult]
      rw [ite_eq_left hstrict]
    obtain ⟨w, hw, hW⟩ := gridHeight_attains ((face_nonneg hh x ha hk).trans_lt hstrict)
    change H = f w at hW
    have hwc := hcompat w hw
    have hlw : (H : ℝ) = likelihood w.1 w.2 k x := by rw [hW]; exact slice_height_cast hwc
    have hout (p : ℕ × ℕ) (hp : inSlice x k p) (hN : C ≤ p.2) :
        likelihood p.1 p.2 k x < (H : ℝ) :=
      fixed_tail_loses hh x ha hk hstrict (hp ⟨0, hh⟩).1 hN
    have hwG : w ∈ G := (mem_heldGrid hh).mpr ⟨hwc, lt_of_not_ge fun H ↦
      (lt_irrefl _) ((hout w hwc H).trans_eq hlw)⟩
    have hHT : H ≤ T := hW ▸ gridHeight_ge hwG
    obtain ⟨v, hv, hV⟩ := gridHeight_attains
      (((face_nonneg hh x ha hk).trans_lt hstrict).trans_le hHT)
    change T = f v at hV
    rw [hr]
    refine ⟨?_, ?_, ?_⟩
    · intro p hp
      change likelihood p.1 p.2 k x ≤ (T : ℝ)
      by_cases hN : p.2 < C
      · rw [← slice_height_cast hp]
        exact Rat.cast_le.mpr (gridHeight_ge ((mem_heldGrid hh).mpr ⟨hp, hN⟩))
      · exact (hout p hp (le_of_not_gt hN)).le.trans (Rat.cast_le.mpr hHT)
    · intro Z hZ
      change (T : ℝ) ≤ Z
      rw [hV, slice_height_cast (mem_heldGrid hh |>.mp hv).1]
      exact hZ v (mem_heldGrid hh |>.mp hv).1
    · intro p hp
      change (p ∈ G.filter (fun q ↦ f q = T) ∨ (0 ≤ p.2 ∧ ∃ e ∈ (∅ : Finset ℤ), _)) ↔
        likelihood p.1 p.2 k x = (T : ℝ)
      have he : f p = T ↔ likelihood p.1 p.2 k x = (T : ℝ) := by
        rw [← slice_height_cast hp, Rat.cast_inj]
      simp only [mem_filter, notMem_empty, false_and, exists_false, and_false, or_false, he]
      exact ⟨And.right, fun he' ↦ ⟨(mem_heldGrid hh).mpr ⟨hp, lt_of_not_ge fun hN ↦
        (hout p hp hN).not_ge ((Rat.cast_le.mpr hHT).trans_eq he'.symm)⟩, he'⟩⟩
  · have hr : r = ⟨F, pre.filter (fun p ↦ f p = F), B,
        (R.filter (fun t ↦ f (residuePoint x k t) = F)).image Prod.fst⟩ := by
      dsimp only [r, sliceResult]
      rw [ite_eq_right hstrict]
    have hsmall (v : ℕ × ℕ) (hv : v ∈ candidates) :
        likelihood v.1 v.2 k x ≤ (F : ℝ) := by
      rw [← slice_height_cast (hcompat v hv)]
      exact Rat.cast_le.mpr ((gridHeight_ge hv).trans (le_of_not_gt hstrict))
    have htail (v : ℕ × ℕ) (hv : inSlice x k v) (hN : B ≤ v.2)
        (hm : IsMaxOn (fun j ↦ likelihood j v.2 k x) (compositionDomain v.2 k x) v.1) :
        ∃ t ∈ R, ((h * k : ℕ) : ℤ) * (v.1 : ℤ) = (total x : ℤ) * (v.2 : ℤ) + t.1 := by
      obtain ⟨e, he, hrel⟩ := offset_of_composition_winner hh x hk ha had
        ((le_max_left _ _).trans hN)
        ⟨(hv ⟨0, hh⟩).1, fun i ↦ (hv i).2.2⟩ hm
      exact ⟨(e, v.2 % (h * k)), choose_residue x (ha.trans had) he hrel, hrel⟩
    have hbound (v : ℕ × ℕ) (hv : inSlice x k v) : likelihood v.1 v.2 k x ≤ (F : ℝ) := by
      by_cases hN : v.2 < B
      · exact hsmall _ (mem_union_left _ ((mem_heldGrid hh).mpr ⟨hv, hN⟩))
      · obtain ⟨u, hu, hm, hvu⟩ := composition_best hh x hv
        obtain ⟨t, ht, hrel⟩ := htail (u, v.2) hu (le_of_not_gt hN) hm
        have hcmp := (tail_row_comparison hh x hk ha had (le_of_not_gt hN) hu ht hrel).1
        have hW := hsmall _ (mem_union_right _ (mem_image.mpr ⟨t, ht, rfl⟩))
        exact hvu.trans (le_of_not_gt (fun H ↦ hW.not_gt (hcmp.mp H)))
    rw [hr]
    refine ⟨hbound, fun _ hZ ↦ face_reachable hh x ha hk hZ, ?_⟩
    intro v hv
    change (v ∈ pre.filter (fun p ↦ f p = F) ∨
      (B ≤ v.2 ∧ ∃ e ∈ (R.filter (fun t ↦ f (residuePoint x k t) = F)).image Prod.fst,
        ((h * k : ℕ) : ℤ) * (v.1 : ℤ) = (total x : ℤ) * (v.2 : ℤ) + e)) ↔
      likelihood v.1 v.2 k x = (F : ℝ)
    have he : f v = F ↔ likelihood v.1 v.2 k x = (F : ℝ) := by
      rw [← slice_height_cast hv, Rat.cast_inj]
    constructor
    · rintro (hp | ⟨hN, e, he', hrel⟩)
      · exact he.mp (mem_filter.mp hp).2
      · obtain ⟨t, ht, rfl⟩ := mem_image.mp he'
        obtain ⟨ht₁, ht₂⟩ := mem_filter.mp ht
        apply (tail_row_comparison hh x hk ha had hN hv ht₁ hrel).2.mpr
        rw [← slice_height_cast (residuePoint_spec hk ha had ht₁).2.2]
        exact congrArg (fun q : ℚ ↦ (q : ℝ)) ht₂
    · intro hE
      by_cases hN : v.2 < B
      · exact Or.inl (mem_filter.mpr ⟨(mem_heldGrid hh).mpr ⟨hv, hN⟩, he.mpr hE⟩)
      · have hm : IsMaxOn (fun j ↦ likelihood j v.2 k x) (compositionDomain v.2 k x) v.1 := by
          intro j hj
          have hc : inSlice x k (j, v.2) := fun i ↦ ⟨hj.1, (hv i).2.1, hj.2 i⟩
          exact (hbound _ hc).trans_eq hE.symm
        obtain ⟨t, ht, hrel⟩ := htail v hv (le_of_not_gt hN) hm
        have hcmp := (tail_row_comparison hh x hk ha had (le_of_not_gt hN) hv ht hrel).2.mp hE
        rw [← slice_height_cast (residuePoint_spec hk ha had ht).2.2, Rat.cast_inj] at hcmp
        exact Or.inr ⟨le_of_not_gt hN, t.1, mem_image.mpr ⟨t, mem_filter.mpr ⟨ht, hcmp⟩, rfl⟩, hrel⟩

private def grid {h : ℕ} (x : Fin h → ℕ) (C : ℕ) : Finset Urn :=
  ((range C).product ((range C).product (range C))).filter
    fun p ↦ ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)

private theorem mem_grid {h : ℕ} (hh : 0 < h) {x : Fin h → ℕ} {C : ℕ} {p : Urn} :
    p ∈ grid x C ↔ p ∈ domain x ∧ p.2.1 < C := by
  constructor
  · intro hp
    obtain ⟨hp, hc⟩ := mem_filter.mp hp
    exact ⟨hc, mem_range.mp (mem_product.mp (mem_product.mp hp).2).1⟩
  · rintro ⟨hc, hN⟩
    have H := hc ⟨0, hh⟩
    exact mem_filter.mpr ⟨mem_product.mpr ⟨mem_range.mpr (H.1.trans_lt hN),
      mem_product.mpr ⟨mem_range.mpr hN, mem_range.mpr (H.2.1.trans_lt hN)⟩⟩, hc⟩

private theorem grid_height_no_tie {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (C : ℕ) :
    (gridHeight (grid x C) (heightQ x) : ℝ) ≠ poisson x := by
  by_cases hpos : 0 < gridHeight (grid x C) (heightQ x)
  · obtain ⟨p, hp, hv⟩ := gridHeight_attains hpos
    rw [hv, height_cast x ((mem_grid hh).mp hp).1]
    exact D6HyperPoisson.no_finite_poisson_tie hh x hx ((mem_grid hh).mp hp).1
  · exact ((Rat.cast_nonpos.mpr (le_of_not_gt hpos)).trans_lt
      ((poisson_bracket hh x hx 0).1.trans_le (poisson_bracket hh x hx 0).2.1)).ne

private theorem poisson_comparison_exists {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) {b : ℚ} (hb : (b : ℝ) ≠ poisson x) :
    ∃ n, b < poissonLower x n ∨ poissonUpper x n < b := by
  rcases lt_or_gt_of_ne hb with hlt | hgt
  · obtain ⟨n, hn⟩ := poisson_lower_separates hh x hx hlt
    exact ⟨n, Or.inl (Rat.cast_lt.mp hn)⟩
  · obtain ⟨n, _, hn⟩ := poisson_upper_separates hh x hx hgt 0
    exact ⟨n, Or.inr (Rat.cast_lt.mp hn)⟩

private def abovePoisson {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (b : ℚ) (hb : (b : ℝ) ≠ poisson x) : Bool :=
  decide (poissonUpper x (Nat.find (poisson_comparison_exists hh x hx hb)) < b)

private theorem abovePoisson_iff {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) {b : ℚ} (hb : (b : ℝ) ≠ poisson x) :
    abovePoisson hh x hx b hb = true ↔ poisson x < (b : ℝ) := by
  let n := Nat.find (poisson_comparison_exists hh x hx hb)
  change decide (poissonUpper x n < b) = true ↔ _
  rw [decide_eq_true_eq]
  constructor
  · exact fun H ↦ (poisson_bracket hh x hx n).2.2.1.trans_lt (Rat.cast_lt.mpr H)
  · intro H
    rcases Nat.find_spec (poisson_comparison_exists hh x hx hb) with H' | H'
    · exact ((H.trans_le (Rat.cast_lt.mpr H').le).not_ge
        (poisson_bracket hh x hx n).2.1).elim
    · exact H'

private def overWinners {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : meanQ x ≤ varianceQ x) : Finset Urn :=
  let C := poissonPopulationCutoff hh x hx hv
  let G := grid x C
  let H := gridHeight G (heightQ x)
  if abovePoisson hh x hx H (grid_height_no_tie hh x hx C) then
    G.filter (fun p ↦ heightQ x p = H)
  else ∅

private theorem poisson_winner_strict {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : meanQ x ≤ varianceQ x) {p : Urn}
    (hp : p ∈ domain x) (hmax : IsMaxOn (height x) (domain x) p) :
    poisson x < height x p := by
  have hV : BinomialSize.mean x ≤ BinomialSize.variance x := by
    rw [← mean_cast, ← variance_cast]
    exact_mod_cast hv
  obtain ⟨C, _, hEq⟩ := MC2HyperGrid.poisson_grid hh x hx hV
  have hp' : p ∈ {p ∈ domain x | IsMaxOn (height x) (domain x) p} := ⟨hp, hmax⟩
  change {p ∈ domain x | IsMaxOn (height x) (domain x) p} =
    {p ∈ {p ∈ domain x | p.2.1 < C} |
      poisson x < height x p ∧ IsMaxOn (height x) {p ∈ domain x | p.2.1 < C} p} at hEq
  rw [hEq] at hp'
  exact hp'.2.1

/-- Every global winner with positive total count is inside the
computable cutoff for its dispersion branch. -/
theorem winner_bounds {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) (hx : 0 < ∑ i, x i)
    {p : Urn} (hp : p ∈ domain x) (hm : IsMaxOn (height x) (domain x) p) :
    (∀ hv : varianceQ x < meanQ x,
      min p.1 p.2.2 < underDesignCutoff hh x hx hv ∨ p.2.1 < underPopulationCutoff x) ∧
    (∀ hv : meanQ x ≤ varianceQ x, p.2.1 < poissonPopulationCutoff hh x hx hv) := by
  constructor
  · intro hv
    obtain ⟨⟨d, hd, _, he, _⟩, hloss⟩ := under_cutoffs hh x hx hv
    have hf : (underFaceHeight hh x hx hv : ℝ) ≤ height x p := by
      rw [he]
      exact face_reachable hh x hx hd (fun v hc ↦ hm (a := (v.1, v.2, d)) hc)
    exact Or.inl (lt_of_not_ge fun hs ↦
      (hloss _ _ _ hp hs (Nat.zero_le _)).not_ge hf)
  · intro hv
    exact lt_of_not_ge fun hN ↦ (poisson_cutoff hh x hx hv _ _ _ hp hN).not_gt
      (poisson_winner_strict hh x hx hv hp hm)

private theorem over_winners_spec {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : meanQ x ≤ varianceQ x) (p : Urn) :
    p ∈ overWinners hh x hx hv ↔ p ∈ domain x ∧ IsMaxOn (height x) (domain x) p := by
  let C := poissonPopulationCutoff hh x hx hv
  let G := grid x C
  let H := gridHeight G (heightQ x)
  let b := abovePoisson hh x hx H (grid_height_no_tie hh x hx C)
  change p ∈ (if b = true then G.filter (fun p ↦ heightQ x p = H) else ∅) ↔ _
  have hout (p : Urn) (hp : p ∈ domain x) (hN : C ≤ p.2.1) : height x p < poisson x :=
    poisson_cutoff hh x hx hv _ _ _ hp hN
  have hstrict (hp : p ∈ domain x) (hm : IsMaxOn (height x) (domain x) p) :
      p ∈ G ∧ poisson x < (H : ℝ) := by
    have hP := poisson_winner_strict hh x hx hv hp hm
    have hG : p ∈ G := (mem_grid hh).mpr ⟨hp, lt_of_not_ge fun hN ↦ (hout p hp hN).not_gt hP⟩
    have hle : (heightQ x p : ℝ) ≤ (H : ℝ) := Rat.cast_le.mpr (gridHeight_ge hG)
    rw [height_cast x hp] at hle
    exact ⟨hG, hP.trans_le hle⟩
  split
  · rename_i hb
    have hP : poisson x < (H : ℝ) := (abovePoisson_iff hh x hx _).mp hb
    rw [mem_filter]
    constructor
    · rintro ⟨hp, he⟩
      have hc := ((mem_grid hh).mp hp).1
      have he' : height x p = (H : ℝ) := (height_cast x hc).symm.trans
        (congrArg (fun q : ℚ ↦ (q : ℝ)) he)
      refine ⟨hc, fun q hq ↦ ?_⟩
      change height x q ≤ height x p
      by_cases hN : q.2.1 < C
      · rw [he', ← height_cast x hq]
        exact Rat.cast_le.mpr (gridHeight_ge ((mem_grid hh).mpr ⟨hq, hN⟩))
      · exact ((hout q hq (le_of_not_gt hN)).trans hP).le.trans_eq he'.symm
    · rintro ⟨hp, hm⟩
      have hG := (hstrict hp hm).1
      have hH : 0 < H := by
        apply (Rat.cast_pos (K := ℝ)).mp
        exact ((poisson_bracket hh x hx 0).1.trans_le (poisson_bracket hh x hx 0).2.1).trans hP
      obtain ⟨q, hq, he⟩ := gridHeight_attains hH
      have hc := ((mem_grid hh).mp hq).1
      refine ⟨hG, (gridHeight_ge hG).antisymm ?_⟩
      have H' := hm hc
      change height x q ≤ height x p at H'
      rw [← height_cast x hc, ← height_cast x hp] at H'
      exact he.trans_le (Rat.cast_le.mp H')
  · rename_i hb
    exact ⟨fun hp ↦ (notMem_empty _ hp).elim, fun ⟨hp, hm⟩ ↦
      (hb ((abovePoisson_iff hh x hx _).mpr (hstrict hp hm).2)).elim⟩

/-! ## All - free procedure -/

/-- A finite grid and finitely many labeled held - design results, or one of
the two saturated branches. The design index set specifies which slice
results are included in the union. -/
inductive WinnerResult
  | constant (count : ℕ)
  | binary (zeros ones : ℕ)
  | scanned (points : Finset Urn) (designs : Finset ℕ) (slices : ℕ → SliceResult)

/-- Interpret the finite output as a set of compatible urns ordered as
(marked count, population, draws). A slice represents both orientations. -/
@[no_expose] def WinnerResult.denotes {h : ℕ} (r : WinnerResult) (x : Fin h → ℕ) : Set Urn :=
  {p ∈ domain x | match r with
    | .constant c =>
        (c = 0 ∧ (p.1 = 0 ∨ p.2.2 = 0)) ∨
          (p.1 = p.2.1 ∧ p.2.2 = c) ∨ (p.2.2 = p.2.1 ∧ p.1 = c)
    | .binary z o =>
        (p.2.2 = 1 ∧ p.1 * (z + o) = o * p.2.1) ∨
          (p.1 = 1 ∧ p.2.2 * (z + o) = o * p.2.1)
    | .scanned G I s =>
        p ∈ G ∨ ∃ d ∈ I,
          (p.2.2 = d ∧ (s d).contains x d (p.1, p.2.1)) ∨
            (p.1 = d ∧ (s d).contains x d (p.2.2, p.2.1))}

private theorem nonconstant_total {h : ℕ} (x : Fin h → ℕ)
    (hnc : ∃ i j, x i ≠ x j) : 0 < total x := by
  obtain ⟨i, j, hij⟩ := hnc
  have hi := count_le_total x i
  have hj := count_le_total x j
  omega

private theorem nonconstant_total_lt {h : ℕ} (x : Fin h → ℕ)
    (hnc : ∃ i j, x i ≠ x j) {d : ℕ} (hd : d ∈ BinomialSize.feasible x) :
    total x < h * d := by
  obtain ⟨i, j, hij⟩ := hnc
  have hlt : x i < d ∨ x j < d := by have := hd i; have := hd j; omega
  have h : (∑ i, x i) < ∑ _ : Fin h, d :=
    sum_lt_sum (fun t _ ↦ hd t) (hlt.elim (fun H ↦ ⟨i, mem_univ _, H⟩) (fun H ↦ ⟨j, mem_univ _, H⟩))
  simpa [total, nsmul_eq_mul] using h

private def underWinners {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hx : 0 < total x) (hv : varianceQ x < meanQ x) : WinnerResult :=
  let S := underDesignCutoff hh x hx hv
  let F := underFaceHeight hh x hx hv
  let I := faceGrid x S
  let s := sliceResult x
  let H := I.fold max F (fun d ↦ (s d).value)
  let G := (grid x (underPopulationCutoff x)).filter (fun p ↦ S ≤ min p.1 p.2.2 ∧ heightQ x p = H)
  .scanned G (I.filter (fun d ↦ (s d).value = H)) s

private theorem under_winners_spec {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hnc : ∃ i j, x i ≠ x j) (hv : varianceQ x < meanQ x) (p : Urn) :
    p ∈ (underWinners hh x (nonconstant_total x hnc) hv).denotes x ↔
      p ∈ domain x ∧ IsMaxOn (height x) (domain x) p := by
  let hx := nonconstant_total x hnc
  let S := underDesignCutoff hh x hx hv
  let F := underFaceHeight hh x hx hv
  let I := faceGrid x S
  let s := sliceResult x
  let H := I.fold max F (fun d ↦ (s d).value)
  let G := (grid x (underPopulationCutoff x)).filter (fun p ↦ S ≤ min p.1 p.2.2 ∧ heightQ x p = H)
  have hF : F ≤ H := (le_fold_max _).mpr (Or.inl le_rfl)
  have hSval (d : ℕ) (hd : d ∈ I) : (s d).value ≤ H :=
    (le_fold_max _).mpr (Or.inr ⟨d, hd, le_rfl⟩)
  have feas (d : ℕ) (hd : d ∈ I) : d ∈ BinomialSize.feasible x :=
    (feasible_iff x d).mpr (mem_filter.mp hd).2
  have hs (d : ℕ) (hd : d ∈ I) := slice_result_spec hh x (feas d hd) hx
    (nonconstant_total_lt x hnc (feas d hd))
  obtain ⟨⟨d, hd, _, hdF, _⟩, hout⟩ := under_cutoffs hh x hx hv
  change F = faceQ x d at hdF
  have hloss (q : Urn) (hq : q ∈ domain x) (hmin : S ≤ min q.1 q.2.2) :
      height x q < (F : ℝ) := hout _ _ _ hq hmin (by simp [underPopulationCutoff])
  have hI (q : Urn) (hq : q ∈ domain x) (hqS : min q.1 q.2.2 < S) :
      (q.2.2 = min q.1 q.2.2 ∧ q.2.2 ∈ I) ∨ (q.1 = min q.1 q.2.2 ∧ q.1 ∈ I) := by
    rcases min_choice q.1 q.2.2 with he | he
    · exact Or.inr ⟨he.symm, mem_filter.mpr ⟨mem_range.mpr (he ▸ hqS),
        (feasible_iff x _).mp (fun i ↦ (hq i).2.2.1)⟩⟩
    · exact Or.inl ⟨he.symm, mem_filter.mpr ⟨mem_range.mpr (he ▸ hqS),
        (feasible_iff x _).mp (fun i ↦ (hq i).2.2.2.1)⟩⟩
  have hb (q : Urn) (hq : q ∈ domain x) : height x q ≤ (H : ℝ) := by
    by_cases hmin : S ≤ min q.1 q.2.2
    · exact (hloss q hq hmin).le.trans (Rat.cast_le.mpr hF)
    · rcases hI q hq (lt_of_not_ge hmin) with ⟨_, hI'⟩ | ⟨_, hI'⟩
      · exact ((hs _ hI').1 (q.1, q.2.1) hq).trans (Rat.cast_le.mpr (hSval _ hI'))
      · unfold height
        rw [likelihood_swap]
        exact ((hs _ hI').1 (q.2.2, q.2.1) (fun i ↦ compatible_swap (hq i))).trans
          (Rat.cast_le.mpr (hSval _ hI'))
  have hequal (hp : p ∈ domain x) :
      IsMaxOn (height x) (domain x) p ↔ height x p = (H : ℝ) := by
    constructor
    · intro hm
      refine (hb p hp).antisymm ?_
      have hB : (F : ℝ) ≤ height x p := by
        rw [hdF]
        exact face_reachable hh x hx hd (fun v hc ↦ hm (a := (v.1, v.2, d)) hc)
      have hI' : ∀ j ∈ I, ((s j).value : ℝ) ≤ height x p :=
        fun j hj ↦ (hs _ hj).2.1 _ (fun v hc ↦ hm (a := (v.1, v.2, j)) hc)
      rcases (le_fold_max _).mp (le_rfl : I.fold max F (fun d ↦ (s d).value) ≤ H) with
        h | ⟨j, hj, h⟩
      · exact (Rat.cast_le.mpr h).trans hB
      · exact (Rat.cast_le.mpr h).trans (hI' j hj)
    · intro he q hq
      exact (hb q hq).trans_eq he.symm
  change (p ∈ domain x ∧ (p ∈ G ∨ ∃ j ∈ I.filter (fun j ↦ (s j).value = H),
    (p.2.2 = j ∧ (s j).contains x j (p.1, p.2.1)) ∨
    (p.1 = j ∧ (s j).contains x j (p.2.2, p.2.1)))) ↔ _
  constructor
  · rintro ⟨hp, hG | ⟨j, hj, hc_J | hc_J⟩⟩
    · exact (Nat.not_lt_zero _ ((mem_grid hh).mp (mem_filter.mp hG).1).2).elim
    · have Hj := mem_filter.mp hj
      obtain ⟨he, hc⟩ := hc_J
      subst j
      have H' := (hs _ Hj.1).2.2 (p.1, p.2.1) hp |>.mp hc
      change height x p = _ at H'
      rw [Hj.2] at H'
      exact ⟨hp, (hequal hp).mpr H'⟩
    · have Hj := mem_filter.mp hj
      obtain ⟨he, hc⟩ := hc_J
      subst j
      have H' := (hs _ Hj.1).2.2 (p.2.2, p.2.1) (fun i ↦ compatible_swap (hp i)) |>.mp hc
      rw [Hj.2, likelihood_swap] at H'
      exact ⟨hp, (hequal hp).mpr H'⟩
  · rintro ⟨hp, hm⟩
    have hE := (hequal hp).mp hm
    have hmin : min p.1 p.2.2 < S :=
      lt_of_not_ge (fun he ↦ (hloss p hp he).not_ge ((Rat.cast_le.mpr hF).trans_eq hE.symm))
    refine ⟨hp, Or.inr ?_⟩
    rcases hI p hp hmin with ⟨_, hpI⟩ | ⟨_, hpI⟩
    · have H' := (hs _ hpI).1 (p.1, p.2.1) hp
      change height x p ≤ _ at H'
      rw [hE] at H'
      have he := (hSval _ hpI).antisymm (Rat.cast_le.mp H')
      refine ⟨p.2.2, mem_filter.mpr ⟨hpI, he⟩, Or.inl ⟨rfl, ?_⟩⟩
      apply ((hs _ hpI).2.2 (p.1, p.2.1) hp).mpr
      rw [he]
      exact hE
    · have hc : inSlice x p.1 (p.2.2, p.2.1) := fun i ↦ compatible_swap (hp i)
      have H' := (hs _ hpI).1 (p.2.2, p.2.1) hc
      change likelihood p.2.2 p.2.1 p.1 x ≤ _ at H'
      rw [likelihood_swap] at H'
      change height x p ≤ _ at H'
      rw [hE] at H'
      have he := (hSval _ hpI).antisymm (Rat.cast_le.mp H')
      refine ⟨p.1, mem_filter.mpr ⟨hpI, he⟩, Or.inr ⟨rfl, ?_⟩⟩
      apply ((hs _ hpI).2.2 (p.2.2, p.2.1) hc).mpr
      change likelihood p.2.2 p.2.1 p.1 x = _
      rw [he, likelihood_swap]
      exact hE

private theorem not_constant {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hc : ¬ ∀ i, x i = x ⟨0, hh⟩) : ∃ i j, x i ≠ x j := by
  push Not at hc
  obtain ⟨i, hi⟩ := hc
  exact ⟨i, ⟨0, hh⟩, hi⟩

private def countOf {h : ℕ} (x : Fin h → ℕ) (c : ℕ) : ℕ :=
  (univ.filter (fun i ↦ x i = c)).card

/-- A complete description of the all - free maximizing set. Counts,
likelihoods of finite urns, and all selection tests are computed with
natural, integer, and rational arithmetic. -/
@[no_expose] def allFreeProcedure {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) : WinnerResult :=
  if hc : ∀ i, x i = x ⟨0, hh⟩ then .constant (x ⟨0, hh⟩)
  else if ∀ i, x i = 0 ∨ x i = 1 then .binary (countOf x 0) (countOf x 1)
  else
    let hx := nonconstant_total x (not_constant hh x hc)
    if hv : varianceQ x < meanQ x then underWinners hh x hx hv
    else .scanned (overWinners hh x hx (le_of_not_gt hv)) ∅ (fun _ ↦ ⟨0, ∅, 0, ∅⟩)

private theorem procedure_correct {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    (allFreeProcedure hh x).denotes x = {p ∈ domain x | IsMaxOn (height x) (domain x) p} := by
  unfold allFreeProcedure
  by_cases hc : ∀ i, x i = x ⟨0, hh⟩
  · rw [dite_eq_left hc]
    exact ((MC2HyperGrid.all_free_comparison hh x).1 _ hc).2.symm
  · rw [dite_eq_right hc]
    by_cases hb : ∀ i, x i = 0 ∨ x i = 1
    · rw [ite_eq_left hb]
      have hzero : ∃ i, x i = 0 := by
        by_contra! H
        have hconst (i : Fin h) : x i = 1 := (hb i).resolve_left (H i)
        exact hc (fun i ↦ (hconst i).trans (hconst _).symm)
      have hone : ∃ i, x i = 1 := by
        by_contra! H
        have hconst (i : Fin h) : x i = 0 := (hb i).resolve_right (H i)
        exact hc (fun i ↦ (hconst i).trans (hconst _).symm)
      have he := Base7bHyperBinary.mixed_binary_maximizers x hb hzero hone
      ext p
      change (p ∈ domain x ∧ _) ↔ (p ∈ domain x ∧ IsMaxOn (height x) (domain x) p)
      exact and_congr_right (fun hp ↦ (he p hp).symm)
    · rw [ite_eq_right hb]
      by_cases hv : varianceQ x < meanQ x
      · rw [dite_eq_left hv]
        ext p
        exact under_winners_spec hh x (not_constant hh x hc) hv p
      · rw [dite_eq_right hv]
        let hx := nonconstant_total x (not_constant hh x hc)
        ext p
        change (p ∈ domain x ∧
          (p ∈ overWinners hh x hx (le_of_not_gt hv) ∨ ∃ d ∈ (∅ : Finset ℕ), _)) ↔
          (p ∈ domain x ∧ IsMaxOn (height x) (domain x) p)
        simp only [notMem_empty, false_and, exists_false, or_false]
        exact ⟨fun hp ↦ (over_winners_spec hh x hx (le_of_not_gt hv) p).mp hp.2,
          fun hp ↦ ⟨hp.1, (over_winners_spec hh x hx (le_of_not_gt hv) p).mpr hp⟩⟩

/-- The finite scan and residue output is exactly the complete all - free
maximizing set on every nonempty sample. For the two - point data (0, 1) it
contains both orientations at every positive even population. -/
theorem all_free_comparison {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    (allFreeProcedure hh x).denotes x = {p ∈ domain x | IsMaxOn (height x) (domain x) p} ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let W := (allFreeProcedure (by decide : 0 < 2) y).denotes y
     W = {p ∈ domain y | (p.2.2 = 1 ∧ 2 * p.1 = p.2.1) ∨
       (p.1 = 1 ∧ 2 * p.2.2 = p.2.1)} ∧
     ∀ d > 0, (d, 2 * d, 1) ∈ W ∧ (1, 2 * d, d) ∈ W) := by
  refine ⟨procedure_correct hh x, ?_⟩
  intro y W
  have hy := procedure_correct (by decide : 0 < 2) y
  change W = _ at hy
  rw [hy]
  obtain ⟨he, hw⟩ := Base7bHyperBinary.binary_pair_even_population
  refine ⟨?_, fun d hd ↦ ?_⟩
  · ext p
    exact and_congr_right (fun hp ↦ he p hp)
  · obtain ⟨h₁, h₂, h₃, h₄⟩ := hw d hd
    exact ⟨⟨h₁, h₂⟩, ⟨h₃, h₄⟩⟩

end UnivariateML.HX1Hyper
end
