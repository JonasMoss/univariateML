module

public import UnivariateML.Family.D7BBinom
public import UnivariateML.Family.D8BBinomAlpha

import UnivariateML.Generic.CX1Analytic
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Analysis.Normed.Ring.InfiniteSum
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.SpecialFunctions.Complex.Log
import Mathlib.Analysis.SpecialFunctions.Gamma.Basic
import Mathlib.RingTheory.PowerSeries.Exp
import Mathlib.RingTheory.PowerSeries.Inverse
import Mathlib.RingTheory.PowerSeries.Trunc
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Beta-binomial with alpha held: finite list of global maximizers

The size `N` and `beta = b > 0` are free and `alpha = a > 0` is held at an arbitrary real
number. For every nonempty count sample the global maximizers are the pairs `(N, b N)` over
finitely many sizes, where `b N` is the unique conditional optimum at size `N`.

The earlier files settle all cases except the one where the best finite height equals the
negative-binomial boundary value. Here we show that only finitely many sizes can tie with
that value when no finite fit beats it. No case distinction on `a` is made, so the exceptional
shape `mean^2/(variance - mean)`, at which the first correction in `1/N` vanishes, is included.

Suppose infinitely many sizes tie. Write `x = 1/b`.

1. `log (P(X = 0))` telescopes, so its expansion in `1/N` with a remainder of any order follows
   from a one-step difference equation. Its coefficients are `m! [t^m] (1-e^{-at})/(1-e^{-t})`.
2. For each truncation the conditional optimum is an analytic curve in `x`. Ties along
   a sequence of sizes force the optimized height to be constant to the order of the truncation.
   Both partial scores then vanish to that order along the curve.
3. The two score equations determine the coefficients through a contraction. Weighted
   coefficient norms are bounded uniformly in the truncation order, so the coefficients grow at
   most geometrically. Then `(1-e^{-t}) h(t) = 1-e^{-at}` holds at `t = 2 pi i`, and `a` is an
   integer.
4. For integer `a` the height is an exact finite sum of logarithms and the score equations hold
   exactly for large `b`. By analyticity they persist until `b + N` reaches the largest count,
   where one side has a pole and the other is bounded.

## Deviations

The cutoff `K` is an existence statement, as in the held-beta classification; no bound for it is
computed. Several sizes may tie, and the list keeps all of them. The written proof splits off
the first correction in `1/N` and argues through a convergent functional iteration on complex
disks. Here a bound on truncated real coefficient norms replaces the iteration, and integer
shapes are handled by analytic continuation in place of the semialgebraic procedure.
-/

@[expose] public section

open Set Filter Real
open scoped Topology BigOperators

namespace UnivariateML.AE17BBinomAlpha

private noncomputable def expCoef (c : ℝ) : PowerSeries ℝ :=
  1 - PowerSeries.rescale (-c) (PowerSeries.exp ℝ)

private theorem coeff_expCoef (c : ℝ) (m : ℕ) :
    PowerSeries.coeff m (expCoef c) = (if m = 0 then 1 else 0) - (-c)^m / m.factorial := by
  simp [expCoef, PowerSeries.coeff_one, PowerSeries.coeff_rescale, PowerSeries.coeff_exp,
    div_eq_mul_inv]

/-- Formal coefficients solving `(1-e^{-t}) h(t) = 1-e^{-at}`. -/
private theorem exists_shift_series (a : ℝ) :
    ∃ h : PowerSeries ℝ, PowerSeries.coeff 0 h = a ∧ expCoef 1 * h = expCoef a := by
  have hX (c : ℝ) : ∃ E : PowerSeries ℝ, expCoef c = PowerSeries.X * E ∧
      PowerSeries.constantCoeff E = c := by
    have hd : (PowerSeries.X : PowerSeries ℝ) ∣ expCoef c := by
      rw [PowerSeries.X_dvd_iff, ← PowerSeries.coeff_zero_eq_constantCoeff_apply, coeff_expCoef]
      simp
    obtain ⟨E, hE⟩ := hd
    refine ⟨E, hE, ?_⟩
    have h1 := coeff_expCoef c 1
    rw [hE, show (1 : ℕ) = 0 + 1 from rfl, PowerSeries.coeff_succ_X_mul] at h1
    simpa using h1
  obtain ⟨E, hE, hE0⟩ := hX 1
  obtain ⟨G, hG, hG0⟩ := hX a
  have hinv : E * E⁻¹ = 1 := PowerSeries.mul_inv_cancel E (by rw [hE0]; exact one_ne_zero)
  refine ⟨G * E⁻¹, ?_, ?_⟩
  · rw [PowerSeries.coeff_zero_eq_constantCoeff_apply, map_mul, hG0,
      PowerSeries.constantCoeff_inv, hE0]
    simp
  · rw [hE, hG]
    calc _ = PowerSeries.X * G * (E * E⁻¹) := by ring
      _ = _ := by rw [hinv, mul_one]

/-- Geometric growth of the shift coefficients forces an integer shape. -/
private theorem integer_of_geometric {a : ℝ} (ha : 0 < a) {h : PowerSeries ℝ}
    (hh : expCoef 1 * h = expCoef a) {C R : ℝ}
    (hg : ∀ m : ℕ, |(m.factorial : ℝ) * PowerSeries.coeff m h| ≤ C * R^m) :
    ∃ A : ℕ, a = A := by
  obtain ⟨t, ht⟩ : ∃ t : ℂ, t = 2 * π * Complex.I := ⟨_, rfl⟩
  let T : ℝ := ‖t‖
  have expsum (c : ℝ) : HasSum (fun m : ℕ ↦ ((PowerSeries.coeff m (expCoef c) : ℝ) : ℂ) * t^m)
      (1 - Complex.exp (-(c * t))) := by
    have h1 : HasSum (fun m : ℕ ↦ (if m = 0 then (1 : ℂ) else 0)) 1 := hasSum_ite_eq 0 1
    have h2 : HasSum (fun m : ℕ ↦ (-(c * t))^m / (m.factorial : ℂ)) (Complex.exp (-(c * t))) := by
      rw [Complex.exp_eq_exp_ℂ]
      exact NormedSpace.expSeries_div_hasSum_exp _
    refine (h1.sub h2).congr_fun ?_ 
    intro m
    rw [coeff_expCoef]
    rcases eq_or_ne m 0 with rfl | hm
    · simp
    · push_cast
      simp only [hm, ite_false]
      rw [show -(c * t) = (-(c : ℂ)) * t by ring, mul_pow]
      push_cast
      ring
  have expnorm (c : ℝ) :
      Summable (fun m : ℕ ↦ ‖((PowerSeries.coeff m (expCoef c) : ℝ) : ℂ) * t^m‖) :=
    (expsum c).summable.norm
  have hsum : Summable (fun m : ℕ ↦ ‖((PowerSeries.coeff m h : ℝ) : ℂ) * t^m‖) := by
    refine Summable.of_nonneg_of_le (fun _ ↦ norm_nonneg _) (fun m ↦ ?_)
      ((Real.summable_pow_div_factorial (R * T)).mul_left C)
    have hf : (0 : ℝ) < m.factorial := by positivity
    have H := hg m
    rw [abs_mul, abs_of_pos hf] at H
    rw [norm_mul, norm_pow, Complex.norm_real, Real.norm_eq_abs, mul_pow]
    have H2 : |PowerSeries.coeff m h| ≤ C * R^m / m.factorial := by
      rw [le_div_iff₀ hf]; linarith
    calc |PowerSeries.coeff m h| * ‖t‖^m ≤ C * R^m / m.factorial * ‖t‖^m := by gcongr
      _ = _ := by ring
  have hmul := tsum_mul_tsum_eq_tsum_sum_antidiagonal_of_summable_norm (expnorm 1) hsum
  have hone : Complex.exp (-((1 : ℝ) * t)) = 1 := by
    rw [Complex.exp_eq_one_iff]
    exact ⟨-1, by simp [ht]⟩
  rw [(expsum 1).tsum_eq, hone, sub_self, zero_mul] at hmul
  have hcoef (m : ℕ) : ∑ kl ∈ Finset.antidiagonal m,
      ((PowerSeries.coeff kl.1 (expCoef 1) : ℝ) : ℂ) * t^kl.1 *
        (((PowerSeries.coeff kl.2 h : ℝ) : ℂ) * t^kl.2) =
      ((PowerSeries.coeff m (expCoef a) : ℝ) : ℂ) * t^m := by
    rw [← hh, PowerSeries.coeff_mul]
    push_cast
    rw [Finset.sum_mul]
    refine Finset.sum_congr rfl fun kl hkl ↦ ?_
    rw [← Finset.mem_antidiagonal.mp hkl, pow_add]
    ring
  simp only [hcoef] at hmul
  rw [(expsum a).tsum_eq] at hmul
  have hexp : Complex.exp (-(a * t)) = 1 := (sub_eq_zero.mp hmul.symm).symm
  obtain ⟨n, hn⟩ := Complex.exp_eq_one_iff.mp hexp
  have hpi : (2 * π * Complex.I : ℂ) ≠ 0 := by simp [Real.pi_ne_zero]
  have hn' : (-(a : ℂ)) = n := by
    apply mul_right_cancel₀ hpi
    rw [← hn]; rw [ht]; ring
  have hr : -a = n := by exact_mod_cast hn'
  refine ⟨(-n).toNat, ?_⟩
  have hnn : 0 ≤ -n := by
    have : (n : ℝ) < 0 := by linarith
    have : n < 0 := by exact_mod_cast this
    omega
  have : (((-n).toNat : ℤ) : ℝ) = ((-n : ℤ) : ℝ) := by rw [Int.toNat_of_nonneg hnn]
  push_cast at this
  have h2 : (((-n).toNat : ℕ) : ℝ) = -(n : ℝ) := by exact_mod_cast this
  rw [h2]; linarith

private theorem poly_bound {p : Polynomial ℝ} {d : ℕ} (h : Polynomial.X ^ d ∣ p) :
    ∃ C, 0 ≤ C ∧ ∀ t ∈ Icc (0 : ℝ) 1, |p.eval t| ≤ C * t^d := by
  obtain ⟨q, rfl⟩ := h
  obtain ⟨C, hC⟩ := isCompact_Icc.exists_bound_of_continuousOn
    (s := Icc (0 : ℝ) 1) q.continuous.continuousOn
  refine ⟨|C|, abs_nonneg _, fun t ht ↦ ?_⟩
  have h0 : (0 : ℝ) ≤ t^d := pow_nonneg ht.1 _
  simp only [Polynomial.eval_mul, Polynomial.eval_pow, Polynomial.eval_X, abs_mul, abs_of_nonneg h0]
  have := (hC t ht).trans (le_abs_self C)
  rw [Real.norm_eq_abs] at this
  nlinarith

private theorem trunc_eval (f : PowerSeries ℝ) (d : ℕ) (t : ℝ) :
    (PowerSeries.trunc d f).eval t = ∑ m ∈ Finset.range d, PowerSeries.coeff m f * t^m := by
  rw [← Polynomial.eval₂_id, PowerSeries.eval₂_trunc_eq_sum_range]
  simp

private theorem exp_trunc_bound {c : ℝ} (hc : 0 < c) {d : ℕ} (hd : 0 < d) :
    ∃ C, 0 ≤ C ∧ ∀ t, 0 ≤ t → c * t ≤ 1 →
      |(1 - exp (-(c*t))) - (PowerSeries.trunc d (expCoef c)).eval t| ≤ C * t^d := by
  refine ⟨c^d * ((d.succ : ℝ) * ((d.factorial : ℝ) * d)⁻¹), by positivity, fun t ht hct ↦ ?_⟩
  have habs : |-(c*t)| = c*t := by rw [abs_neg, abs_of_nonneg (by positivity)]
  have H := Real.exp_bound (x := -(c*t)) (by rw [habs]; exact hct) hd
  have he : (1 - exp (-(c*t))) - (PowerSeries.trunc d (expCoef c)).eval t =
      -(exp (-(c*t)) - ∑ m ∈ Finset.range d, (-(c*t))^m / m.factorial) := by
    rw [trunc_eval]
    simp only [coeff_expCoef, sub_mul, Finset.sum_sub_distrib]
    have h1 : ∑ m ∈ Finset.range d, (if m = 0 then (1 : ℝ) else 0) * t^m = 1 := by
      simp [Finset.sum_ite_eq', hd]
    have h2 : ∑ m ∈ Finset.range d, (-c)^m / (m.factorial : ℝ) * t^m =
        ∑ m ∈ Finset.range d, (-(c*t))^m / (m.factorial : ℝ) := by
      refine Finset.sum_congr rfl fun m _ ↦ ?_
      rw [show -(c*t) = -c*t by ring, mul_pow]; ring
    rw [h1, h2]; ring
  rw [he, abs_neg]
  refine H.trans (le_of_eq ?_)
  rw [habs, mul_pow]
  push_cast
  ring

/-- The bracket whose Laplace transform is the shift error. -/
private theorem bracket_bound {a : ℝ} (ha : 0 < a) {h : PowerSeries ℝ}
    (hh : expCoef 1 * h = expCoef a) {d : ℕ} (hd : 0 < d) :
    ∃ C, 0 ≤ C ∧ ∀ t, 0 ≤ t →
      |(exp (-t) - 1) * (∑ m ∈ Finset.range d, PowerSeries.coeff m h * t^m) +
        1 - exp (-(a*t))| ≤ C * t^d := by
  obtain ⟨C1, hC1, H1⟩ := exp_trunc_bound one_pos hd
  obtain ⟨C2, hC2, H2⟩ := exp_trunc_bound ha hd
  let q := PowerSeries.trunc d (expCoef 1) * PowerSeries.trunc d h - PowerSeries.trunc d (expCoef a)
  have hq : Polynomial.X^d ∣ q := by
    rw [Polynomial.X_pow_dvd_iff]
    intro m hm
    rw [Polynomial.coeff_sub, PowerSeries.coeff_trunc, ite_eq_left hm, ← hh,
      PowerSeries.coeff_mul_eq_coeff_trunc_mul_trunc _ _ hm]
    simp [← Polynomial.coeff_coe]
  obtain ⟨C3, hC3, H3⟩ := poly_bound hq
  let t0 : ℝ := min 1 (1/a)
  have ht0 : 0 < t0 := lt_min one_pos (by positivity)
  have ht1 : t0 ≤ 1 := min_le_left _ _
  let S : ℝ := ∑ m ∈ Finset.range d, |PowerSeries.coeff m h|
  have hS : 0 ≤ S := Finset.sum_nonneg fun _ _ ↦ abs_nonneg _
  refine ⟨C1*S + C2 + C3 + (S+2)/t0^d, by positivity, fun t ht ↦ ?_⟩
  have htd : 0 ≤ t^d := pow_nonneg ht _
  have hrest : 0 ≤ (S+2)/t0^d := by positivity
  rcases le_total t t0 with hle | hge
  · have hta : a * t ≤ 1 := by
      have := hle.trans (min_le_right _ _)
      rw [le_div_iff₀ ha] at this; linarith
    have e1 := H1 t ht (by linarith)
    have e2 := H2 t ht hta
    have e3 := H3 t ⟨ht, hle.trans ht1⟩
    rw [one_mul] at e1
    have hP : |(PowerSeries.trunc d h).eval t| ≤ S := by
      rw [trunc_eval]
      refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun m _ ↦ ?_)
      rw [abs_mul, abs_of_nonneg (pow_nonneg ht m)]
      exact mul_le_of_le_one_right (abs_nonneg _) (pow_le_one₀ ht (hle.trans ht1))
    rw [← trunc_eval]
    have hs : (exp (-t) - 1) * (PowerSeries.trunc d h).eval t + 1 - exp (-(a*t)) =
        -(((1 - exp (-t)) - (PowerSeries.trunc d (expCoef 1)).eval t) *
          (PowerSeries.trunc d h).eval t) +
        ((1 - exp (-(a*t))) - (PowerSeries.trunc d (expCoef a)).eval t) - q.eval t := by
      simp only [q, Polynomial.eval_sub, Polynomial.eval_mul]; ring
    rw [hs]
    have e4 : |((1 - exp (-t)) - (PowerSeries.trunc d (expCoef 1)).eval t) *
          (PowerSeries.trunc d h).eval t| ≤ C1 * t^d * S := by
      rw [abs_mul]; exact mul_le_mul e1 hP (abs_nonneg _) (by positivity)
    have := abs_le.mp e4
    have := abs_le.mp e2
    have := abs_le.mp e3
    have : 0 ≤ (S+2)/t0^d * t^d := by positivity
    rw [abs_le]
    constructor <;> nlinarith
  · have hone : 1 ≤ t / t0 := (one_le_div ht0).mpr hge
    have htt : t ≤ t / t0 := le_div_self ht ht0 ht1
    have hpow : ∀ m ≤ d, t^m ≤ t^d / t0^d := fun m hm ↦ by
      rw [← div_pow]
      exact (pow_le_pow_left₀ ht htt m).trans (pow_le_pow_right₀ hone hm)
    have hP : |∑ m ∈ Finset.range d, PowerSeries.coeff m h * t^m| ≤ S * (t^d / t0^d) := by
      rw [Finset.sum_mul]
      refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun m hm ↦ ?_)
      rw [abs_mul, abs_of_nonneg (pow_nonneg ht m)]
      exact mul_le_mul_of_nonneg_left (hpow m (Finset.mem_range.mp hm).le) (abs_nonneg _)
    have h1 := hpow 0 (Nat.zero_le _)
    rw [pow_zero] at h1
    have e1 : |exp (-t) - 1| ≤ 1 := by
      have := exp_pos (-t)
      have : exp (-t) ≤ 1 := exp_le_one_iff.mpr (by linarith)
      rw [abs_le]; constructor <;> linarith
    have e2 : |1 - exp (-(a*t))| ≤ 1 := by
      have := exp_pos (-(a*t))
      have : exp (-(a*t)) ≤ 1 := exp_le_one_iff.mpr (by have := mul_nonneg ha.le ht; linarith)
      rw [abs_le]; constructor <;> linarith
    have e3 : |(exp (-t) - 1) * ∑ m ∈ Finset.range d, PowerSeries.coeff m h * t^m| ≤
        S * (t^d / t0^d) := by
      rw [abs_mul]
      calc _ ≤ 1 * |∑ m ∈ Finset.range d, PowerSeries.coeff m h * t^m| := by gcongr
        _ ≤ _ := by rw [one_mul]; exact hP
    rw [add_sub_assoc]
    refine (abs_add_le _ _).trans ?_
    have : (S+2)/t0^d * t^d = S * (t^d / t0^d) + 2 * (t^d/t0^d) := by ring
    have : 0 ≤ (C1*S + C2 + C3) * t^d := by positivity
    nlinarith

open MeasureTheory in
private theorem laplace_monomial (m : ℕ) {s : ℝ} (hs : 0 < s) :
    IntegrableOn (fun t : ℝ ↦ t^m * exp (-(s*t))) (Ioi 0) ∧
      ∫ t in Ioi (0 : ℝ), t^m * exp (-(s*t)) = (m.factorial : ℝ) / s^(m+1) := by
  have H := Real.integral_rpow_mul_exp_neg_mul_Ioi (a := (m : ℝ)+1) (r := s) (by positivity) hs
  have hc : ∀ t ∈ Ioi (0 : ℝ), t^((m : ℝ)+1-1) * exp (-(s*t)) = t^m * exp (-(s*t)) := by
    intro t _
    rw [add_sub_cancel_right, Real.rpow_natCast]
  rw [setIntegral_congr_fun measurableSet_Ioi hc] at H
  have hv : (1/s)^((m : ℝ)+1) * Real.Gamma ((m : ℝ)+1) = (m.factorial : ℝ) / s^(m+1) := by
    rw [Real.Gamma_nat_eq_factorial, ← Nat.cast_succ, Real.rpow_natCast]
    rw [one_div, inv_pow, Nat.succ_eq_add_one, div_eq_mul_inv, mul_comm]
  rw [hv] at H
  refine ⟨?_, H⟩
  by_contra hn
  have h0 := integral_undef hn
  rw [H] at h0
  have : 0 < (m.factorial : ℝ) / s^(m+1) := by positivity
  exact this.ne' h0

/-- The derivative error of the shift expansion. -/
private theorem deriv_shift_bound {a : ℝ} (ha : 0 < a) {h : PowerSeries ℝ}
    (hh : expCoef 1 * h = expCoef a) {d : ℕ} (hd : 0 < d) :
    ∃ C, 0 ≤ C ∧ ∀ s, 0 < s →
      |(∑ m ∈ Finset.range d, PowerSeries.coeff m h * ((m.factorial : ℝ) / (s+1)^(m+1))) -
        (∑ m ∈ Finset.range d, PowerSeries.coeff m h * ((m.factorial : ℝ) / s^(m+1))) +
        1/s - 1/(s+a)| ≤ C / s^(d+1) := by
  obtain ⟨C, hC, hB⟩ := bracket_bound ha hh hd
  refine ⟨C * d.factorial, by positivity, fun s hs ↦ ?_⟩
  have h1 := fun m : ℕ ↦ laplace_monomial m (by linarith : (0 : ℝ) < s+1)
  have h2 := fun m : ℕ ↦ laplace_monomial m hs
  have h3 := laplace_monomial 0 hs
  have h4 := laplace_monomial 0 (by linarith : (0 : ℝ) < s+a)
  have i1 : MeasureTheory.IntegrableOn (fun t : ℝ ↦ ∑ m ∈ Finset.range d,
      PowerSeries.coeff m h * (t^m * exp (-((s+1)*t)))) (Ioi 0) :=
    MeasureTheory.integrable_finsetSum _ fun m _ ↦ (h1 m).1.const_mul _
  have i2 : MeasureTheory.IntegrableOn (fun t : ℝ ↦ ∑ m ∈ Finset.range d,
      PowerSeries.coeff m h * (t^m * exp (-(s*t)))) (Ioi 0) :=
    MeasureTheory.integrable_finsetSum _ fun m _ ↦ (h2 m).1.const_mul _
  have e1 : ∫ t in Ioi (0 : ℝ), ∑ m ∈ Finset.range d,
      PowerSeries.coeff m h * (t^m * exp (-((s+1)*t))) =
      ∑ m ∈ Finset.range d, PowerSeries.coeff m h * ((m.factorial : ℝ) / (s+1)^(m+1)) := by
    rw [MeasureTheory.integral_finsetSum _ fun m _ ↦ (h1 m).1.const_mul _]
    exact Finset.sum_congr rfl fun m _ ↦ by rw [MeasureTheory.integral_const_mul, (h1 m).2]
  have e2 : ∫ t in Ioi (0 : ℝ), ∑ m ∈ Finset.range d,
      PowerSeries.coeff m h * (t^m * exp (-(s*t))) =
      ∑ m ∈ Finset.range d, PowerSeries.coeff m h * ((m.factorial : ℝ) / s^(m+1)) := by
    rw [MeasureTheory.integral_finsetSum _ fun m _ ↦ (h2 m).1.const_mul _]
    exact Finset.sum_congr rfl fun m _ ↦ by rw [MeasureTheory.integral_const_mul, (h2 m).2]
  have e3 := h3.2
  have e4 := h4.2
  simp only [Nat.factorial_zero, Nat.cast_one, zero_add, pow_one] at e3 e4
  rw [← e1, ← e2, ← e3, ← e4]
  have g1 := (MeasureTheory.integral_sub i1 i2).symm
  have g2 := (MeasureTheory.integral_add (i1.sub i2) h3.1).symm
  have g3 := (MeasureTheory.integral_sub ((i1.sub i2).add h3.1) h4.1).symm
  simp only [Pi.sub_apply, Pi.add_apply] at g1 g2 g3
  rw [g1, g2, g3]
  have hD := laplace_monomial d hs
  have hv : C * d.factorial / s^(d+1) = ∫ t in Ioi (0 : ℝ), C * (t^d * exp (-(s*t))) := by
    rw [MeasureTheory.integral_const_mul, hD.2]; ring
  rw [hv, ← Real.norm_eq_abs]
  refine MeasureTheory.norm_integral_le_of_norm_le (hD.1.const_mul C) ?_
  refine (MeasureTheory.ae_restrict_iff' measurableSet_Ioi).mpr (Eventually.of_forall fun t ht ↦ ?_)
  have ht' : 0 ≤ t := le_of_lt ht
  have hE : exp (-((s+1)*t)) = exp (-(s*t)) * exp (-t) := by rw [← exp_add]; congr 1; ring
  have hE' : exp (-((s+a)*t)) = exp (-(s*t)) * exp (-(a*t)) := by rw [← exp_add]; congr 1; ring
  have hs1 : ∑ m ∈ Finset.range d, PowerSeries.coeff m h * (t^m * exp (-((s+1)*t))) =
      (exp (-(s*t)) * exp (-t)) * ∑ m ∈ Finset.range d, PowerSeries.coeff m h * t^m := by
    rw [Finset.mul_sum]; exact Finset.sum_congr rfl fun m _ ↦ by rw [hE]; ring
  have hs2 : ∑ m ∈ Finset.range d, PowerSeries.coeff m h * (t^m * exp (-(s*t))) =
      exp (-(s*t)) * ∑ m ∈ Finset.range d, PowerSeries.coeff m h * t^m := by
    rw [Finset.mul_sum]; exact Finset.sum_congr rfl fun m _ ↦ by ring
  simp only [pow_zero, one_mul]
  rw [hs1, hs2, hE', Real.norm_eq_abs]
  rw [show ∀ H : ℝ, exp (-(s*t)) * exp (-t) * H - exp (-(s*t)) * H + exp (-(s*t)) -
      exp (-(s*t)) * exp (-(a*t)) =
      exp (-(s*t)) * ((exp (-t) - 1) * H + 1 - exp (-(a*t))) from fun H ↦ by ring]
  rw [abs_mul, abs_of_pos (exp_pos _)]
  have := mul_le_mul_of_nonneg_left (hB t ht') (exp_pos (-(s*t))).le
  linarith

/-- Truncated correction to `a log s` in the variable `1/s`. -/
private noncomputable def corr (h : PowerSeries ℝ) (d : ℕ) (u : ℝ) : ℝ :=
  -∑ m ∈ Finset.range d, ((m+1).factorial : ℝ) * PowerSeries.coeff (m+1) h / (m+1) * u^(m+1)

private theorem corr_deriv (h : PowerSeries ℝ) (d : ℕ) (u : ℝ) :
    HasDerivAt (corr h d)
      (-∑ m ∈ Finset.range d, ((m+1).factorial : ℝ) * PowerSeries.coeff (m+1) h * u^m) u := by
  unfold corr
  have key : ∀ m ∈ Finset.range d, HasDerivAt
      (fun u : ℝ ↦ ((m+1).factorial : ℝ) * PowerSeries.coeff (m+1) h / (m+1) * u^(m+1))
      (((m+1).factorial : ℝ) * PowerSeries.coeff (m+1) h * u^m) u := ?_
  · exact (HasDerivAt.fun_sum key).neg
  intro m _
  have := (hasDerivAt_pow (m+1) u).const_mul
    (((m+1).factorial : ℝ) * PowerSeries.coeff (m+1) h / (m+1))
  convert! this using 1
  have : (m : ℝ)+1 ≠ 0 := by positivity
  push_cast
  field_simp

/-- The antiderivative used in the telescoping sum. -/
private noncomputable def anti (a : ℝ) (h : PowerSeries ℝ) (d : ℕ) (s : ℝ) : ℝ :=
  a * log s + corr h d (1/s)

private theorem anti_deriv {a : ℝ} {h : PowerSeries ℝ} (h0 : PowerSeries.coeff 0 h = a)
    (d : ℕ) {s : ℝ} (hs : 0 < s) :
    HasDerivAt (anti a h d)
      (∑ m ∈ Finset.range (d+1), PowerSeries.coeff m h * ((m.factorial : ℝ) / s^(m+1))) s := by
  have h1 := (Real.hasDerivAt_log hs.ne').const_mul a
  have h2 : HasDerivAt (fun s : ℝ ↦ 1/s) (-(s^2)⁻¹) s := by
    simpa [one_div] using hasDerivAt_inv hs.ne'
  have h3 := (corr_deriv h d (1/s)).comp s h2
  have H := h1.add h3
  refine H.congr_deriv ?_
  rw [Finset.sum_range_succ', h0, neg_mul_neg, Finset.sum_mul, add_comm]
  congr 1
  · refine Finset.sum_congr rfl fun m _ ↦ ?_
    rw [one_div, inv_pow]
    field_simp
    ring
  · simp

/-- One-step shift error of the truncated logarithmic expansion. -/
private theorem shift_bound {a : ℝ} (ha : 0 < a) {h : PowerSeries ℝ}
    (h0 : PowerSeries.coeff 0 h = a) (hh : expCoef 1 * h = expCoef a) (d : ℕ) :
    ∃ C, 0 ≤ C ∧ ∀ s, 0 < s →
      |anti a h d (s+1) - anti a h d s - log (1+a/s)| ≤ C / s^(d+1) := by
  obtain ⟨C, hC, hB⟩ := deriv_shift_bound ha hh (Nat.succ_pos d)
  let e (s : ℝ) := anti a h d (s+1) - anti a h d s - (log (s+a) - log s)
  let D (s : ℝ) := ∑ m ∈ Finset.range (d+1), PowerSeries.coeff m h * ((m.factorial : ℝ) / s^(m+1))
  have hed {s : ℝ} (hs : 0 < s) : HasDerivAt e (D (s+1) - D s - (1/(s+a) - 1/s)) s := by
    have h1 : HasDerivAt (fun s ↦ anti a h d (s+1)) (D (s+1)) s := by
      exact (anti_deriv h0 d (by linarith : 0 < s+1)).comp_add_const s 1
    have h2 := anti_deriv h0 d hs
    have h3 : HasDerivAt (fun s ↦ log (s+a)) (1/(s+a)) s := by
      simpa using ((hasDerivAt_id s).add_const a).log (by simp; linarith)
    have h4 : HasDerivAt (fun s ↦ log s) (1/s) s := by simpa using Real.hasDerivAt_log hs.ne'
    exact (h1.sub h2).sub (h3.sub h4)
  have hinv : Tendsto (fun s : ℝ ↦ 1/s) atTop (𝓝 0) := by
    simpa [one_div] using tendsto_inv_atTop_zero (𝕜 := ℝ)
  have hinv1 : Tendsto (fun s : ℝ ↦ 1/(s+1)) atTop (𝓝 0) :=
    hinv.comp (tendsto_atTop_add_const_right _ _ tendsto_id)
  have hcorr : ContinuousAt (corr h d) 0 := (corr_deriv h d 0).continuousAt
  have hlog (c : ℝ) : Tendsto (fun s : ℝ ↦ log (s+c) - log s) atTop (𝓝 0) := by
    have h1 : Tendsto (fun s : ℝ ↦ log (1 + c*(1/s))) atTop (𝓝 0) := by
      have := (hinv.const_mul c).const_add 1
      simp only [mul_zero, add_zero] at this
      simpa [Function.comp_def] using (Real.continuousAt_log one_ne_zero).tendsto.comp this
    refine h1.congr' ?_
    filter_upwards [eventually_gt_atTop (max 0 (-c))] with s hs
    have hs0 : 0 < s := (le_max_left _ _).trans_lt hs
    have hsc : 0 < s + c := by linarith [(le_max_right 0 (-c)).trans_lt hs]
    rw [← Real.log_div hsc.ne' hs0.ne']
    congr 1; field_simp
  have he0 : Tendsto e atTop (𝓝 0) := by
    have h1 := hcorr.tendsto.comp hinv1
    have h2 := hcorr.tendsto.comp hinv
    have := ((((hlog 1).const_mul a).add (h1.sub h2))).sub (hlog a)
    simp only [mul_zero, sub_self, add_zero] at this
    refine this.congr fun s ↦ ?_
    simp only [e, anti, Function.comp]
    ring
  let g (s : ℝ) := C * (1/s)^(d+1)
  have hgd {s : ℝ} (hs : 0 < s) : HasDerivAt g (-(C * (d+1) / s^(d+2))) s := by
    have h2 : HasDerivAt (fun s : ℝ ↦ 1/s) (-(s^2)⁻¹) s := by
      simpa [one_div] using hasDerivAt_inv hs.ne'
    have := (h2.pow (d+1)).const_mul C
    refine this.congr_deriv ?_
    simp only [Nat.add_sub_cancel, one_div, inv_pow]
    push_cast
    field_simp
    ring
  have hg0 : Tendsto g atTop (𝓝 0) := by
    have := (hinv.pow (d+1)).const_mul C
    simpa [g] using this
  have hdom {s : ℝ} (hs : 0 < s) : |D (s+1) - D s - (1/(s+a) - 1/s)| ≤ C * (d+1) / s^(d+2) := by
    have := hB s hs
    rw [show D (s+1) - D s - (1/(s+a) - 1/s) = D (s+1) - D s + 1/s - 1/(s+a) by ring]
    refine this.trans ?_
    change C / s^(d+2) ≤ _
    gcongr
    have : (0 : ℝ) ≤ d := Nat.cast_nonneg d
    nlinarith
  have anti1 : AntitoneOn (fun s ↦ e s + g s) (Ioi 0) := by
    refine antitoneOn_of_deriv_nonpos (convex_Ioi 0) ?_ ?_ ?_
    · exact fun s hs ↦ ((hed hs).add (hgd hs)).continuousAt.continuousWithinAt
    · rw [interior_Ioi]
      exact fun s hs ↦ ((hed hs).add (hgd hs)).differentiableAt.differentiableWithinAt
    · rw [interior_Ioi]
      intro s hs
      rw [((hed hs).fun_add (hgd hs)).deriv]
      linarith [(abs_le.mp (hdom hs)).2]
  have mono1 : MonotoneOn (fun s ↦ e s - g s) (Ioi 0) := by
    refine monotoneOn_of_deriv_nonneg (convex_Ioi 0) ?_ ?_ ?_
    · exact fun s hs ↦ ((hed hs).sub (hgd hs)).continuousAt.continuousWithinAt
    · rw [interior_Ioi]
      exact fun s hs ↦ ((hed hs).sub (hgd hs)).differentiableAt.differentiableWithinAt
    · rw [interior_Ioi]
      intro s hs
      rw [((hed hs).fun_sub (hgd hs)).deriv]
      linarith [(abs_le.mp (hdom hs)).1]
  refine ⟨C, hC, fun s hs ↦ ?_⟩
  have l1 : 0 ≤ e s + g s := by
    have := he0.add hg0
    rw [add_zero] at this
    refine le_of_tendsto this ?_
    filter_upwards [eventually_ge_atTop s] with t ht
    exact anti1 hs (hs.trans_le ht) ht
  have l2 : e s - g s ≤ 0 := by
    have := he0.sub hg0
    rw [sub_zero] at this
    refine ge_of_tendsto this ?_
    filter_upwards [eventually_ge_atTop s] with t ht
    exact mono1 hs (hs.trans_le ht) ht
  have hl : log (1+a/s) = log (s+a) - log s := by
    rw [← Real.log_div (by linarith) hs.ne']; congr 1; field_simp
  rw [hl, show C / s^(d+1) = g s by simp [g]; ring, abs_le]
  constructor
  · change -g s ≤ e s; linarith
  · change e s ≤ g s; linarith

/-- The zero-count factor to any order. -/
private theorem zero_factor_bound {a : ℝ} (ha : 0 < a) {h : PowerSeries ℝ}
    (h0 : PowerSeries.coeff 0 h = a) (hh : expCoef 1 * h = expCoef a) (d : ℕ) :
    ∃ C, 0 ≤ C ∧ ∀ (N : ℕ) (b : ℝ), 0 < b →
      |(-∑ j ∈ Finset.range N, log (1+a/(b+j))) -
        (a * log b + corr h d (1/b) - (a * log (b+N) + corr h d (1/(b+N))))| ≤
        N * (C / b^(d+1)) := by
  obtain ⟨C, hC, hB⟩ := shift_bound ha h0 hh d
  refine ⟨C, hC, fun N b hb ↦ ?_⟩
  have key : (-∑ j ∈ Finset.range N, log (1+a/(b+j))) -
      (anti a h d b - anti a h d (b+N)) =
      ∑ j ∈ Finset.range N,
        (anti a h d (b+j+1) - anti a h d (b+j) - log (1+a/(b+j))) := by
    have := Finset.sum_range_sub (fun j : ℕ ↦ anti a h d (b+j)) N
    simp only [Nat.cast_zero, add_zero, Nat.cast_succ, ← add_assoc] at this
    rw [Finset.sum_sub_distrib, this]; ring
  change |_ - (anti a h d b - anti a h d (b+N))| ≤ _
  rw [key]
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  calc _ ≤ ∑ j ∈ Finset.range N, C / b^(d+1) := Finset.sum_le_sum fun j _ ↦ by
        have hbj : 0 < b + j := by positivity
        refine (hB _ hbj).trans ?_
        gcongr
        linarith [Nat.cast_nonneg (α := ℝ) j]
    _ = _ := by simp

section Curve

variable (a : ℝ) (φ : ℝ → ℝ) (M : ℕ) (r : ℕ → ℝ)

/-- The expanded height at reciprocal size `k` and `c = b/N`. -/
private noncomputable def height (k c : ℝ) : ℝ :=
  a * (log c - log (1+c)) + φ (k/c) - φ (k/(1+c)) +
    ∑ j ∈ Finset.range M, r j * (log (1-j*k) - log (1+c-(j+1)*k))

private noncomputable def scoreC (k c : ℝ) : ℝ :=
  a * (1/c - 1/(1+c)) - deriv φ (k/c) * (k/c^2) + deriv φ (k/(1+c)) * (k/(1+c)^2) -
    ∑ j ∈ Finset.range M, r j / (1+c-(j+1)*k)

private noncomputable def scoreK (k c : ℝ) : ℝ :=
  deriv φ (k/c) / c - deriv φ (k/(1+c)) / (1+c) +
    ∑ j ∈ Finset.range M, r j * (-j/(1-j*k) + (j+1)/(1+c-(j+1)*k))

private def Good (k c : ℝ) : Prop :=
  0 < c ∧ DifferentiableAt ℝ φ (k/c) ∧ DifferentiableAt ℝ φ (k/(1+c)) ∧
    ∀ j ∈ Finset.range M, 0 < 1-j*k ∧ 0 < 1+c-(j+1)*k

variable {a φ M r}

private theorem height_hasDerivAt {k c : ℝ → ℝ} {k' c' x : ℝ} (hk : HasDerivAt k k' x)
    (hc : HasDerivAt c c' x) (hg : Good φ M (k x) (c x)) :
    HasDerivAt (fun t ↦ height a φ M r (k t) (c t))
      (k' * scoreK φ M r (k x) (c x) + c' * scoreC a φ M r (k x) (c x)) x := by
  obtain ⟨h0, h1, h2, h3⟩ := hg
  have h1c : 0 < 1 + c x := by linarith
  have d1 := (hc.log h0.ne').sub ((hc.const_add 1).log h1c.ne')
  have d2 := h1.hasDerivAt.comp x (hk.div hc h0.ne')
  have d3 := h2.hasDerivAt.comp x (hk.div (hc.const_add 1) h1c.ne')
  have d4 : HasDerivAt (fun t ↦ ∑ j ∈ Finset.range M,
      r j * (log (1-j*k t) - log (1+c t-(j+1)*k t)))
      (∑ j ∈ Finset.range M, r j * (-(j*k')/(1-j*k x) - (c' - (j+1)*k')/(1+c x-(j+1)*k x))) x := by
    refine HasDerivAt.fun_sum fun j hj ↦ ?_
    obtain ⟨p1, p2⟩ := h3 j hj
    exact ((((hk.const_mul (j : ℝ)).const_sub 1).log p1.ne').sub
      (((hc.const_add 1).sub (hk.const_mul ((j : ℝ)+1))).log p2.ne')).const_mul _
  refine (((d1.const_mul a).add d2).sub d3 |>.add d4).congr_deriv ?_
  unfold scoreK scoreC
  have hs : ∑ j ∈ Finset.range M, r j * (-(j*k')/(1-j*k x) - (c' - (j+1)*k')/(1+c x-(j+1)*k x)) =
      k' * ∑ j ∈ Finset.range M, r j * (-j/(1-j*k x) + (j+1)/(1+c x-(j+1)*k x)) -
      c' * ∑ j ∈ Finset.range M, r j / (1+c x-(j+1)*k x) := by
    rw [Finset.mul_sum, Finset.mul_sum, ← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    ring
  rw [hs]
  have e1 : (k' * c x - k x * c') / c x^2 = k'/c x - c' * (k x/c x^2) := by field_simp
  have e2 : (k' * (1+c x) - k x * c') / (1+c x)^2 = k'/(1+c x) - c' * (k x/(1+c x)^2) := by
    field_simp
  rw [e1, e2]
  ring

private theorem good_eventually {w : ℝ} (hw : 0 < w) (hφ : AnalyticAt ℝ φ 0) :
    ∀ᶠ p : ℝ × ℝ in 𝓝 (0, w), Good φ M p.1 p.2 := by
  have hd : ∀ᶠ y in 𝓝 (0 : ℝ), DifferentiableAt ℝ φ y :=
    hφ.eventually_analyticAt.mono fun _ h ↦ h.differentiableAt
  have hw1 : (1 : ℝ) + w ≠ 0 := by positivity
  have t1 : Tendsto (fun p : ℝ × ℝ ↦ p.1/p.2) (𝓝 (0, w)) (𝓝 0) := by
    have : ContinuousAt (fun p : ℝ × ℝ ↦ p.1/p.2) (0, w) :=
      continuousAt_fst.div continuousAt_snd hw.ne'
    simpa [ContinuousAt] using this
  have t2 : Tendsto (fun p : ℝ × ℝ ↦ p.1/(1+p.2)) (𝓝 (0, w)) (𝓝 0) := by
    have : ContinuousAt (fun p : ℝ × ℝ ↦ p.1/(1+p.2)) (0, w) :=
      continuousAt_fst.div (continuousAt_const.add continuousAt_snd) hw1
    simpa [ContinuousAt] using this
  have h3 : ∀ᶠ p : ℝ × ℝ in 𝓝 (0, w), ∀ j ∈ Finset.range M,
      0 < 1-j*p.1 ∧ 0 < 1+p.2-(j+1)*p.1 := by
    rw [Filter.eventually_all_finset]
    intro j _
    have c1 : ContinuousAt (fun p : ℝ × ℝ ↦ 1-(j : ℝ)*p.1) (0, w) := by fun_prop
    have c2 : ContinuousAt (fun p : ℝ × ℝ ↦ 1+p.2-((j : ℝ)+1)*p.1) (0, w) := by fun_prop
    exact (c1.eventually (lt_mem_nhds (by simp))).and
      (c2.eventually (lt_mem_nhds
        (show 0 < 1 + w - ((j : ℝ)+1) * 0 by rw [mul_zero, sub_zero]; positivity)))
  filter_upwards [continuousAt_snd.eventually (lt_mem_nhds hw), t1.eventually hd,
    t2.eventually hd, h3] with p h0 h1 h2 h3
  exact ⟨h0, h1, h2, h3⟩

private theorem scoreC_analytic {w : ℝ} (hw : 0 < w) (hφ : AnalyticAt ℝ φ 0) :
    AnalyticAt ℝ (fun p : ℝ × ℝ ↦ scoreC a φ M r p.1 p.2) (0, w) := by
  have hw1 : (1 : ℝ) + w ≠ 0 := by positivity
  have f1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ p.1) (0, w) := analyticAt_fst
  have f2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ p.2) (0, w) := analyticAt_snd
  have f3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ 1 + p.2) (0, w) := analyticAt_const.add f2
  have g1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ deriv φ (p.1/p.2)) (0, w) :=
    AnalyticAt.comp_of_eq (g := deriv φ) (f := fun p : ℝ × ℝ ↦ p.1/p.2)
      hφ.deriv (f1.div f2 hw.ne') (by simp)
  have g2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ deriv φ (p.1/(1+p.2))) (0, w) :=
    AnalyticAt.comp_of_eq (g := deriv φ) (f := fun p : ℝ × ℝ ↦ p.1/(1+p.2))
      hφ.deriv (f1.div f3 hw1) (by simp)
  have g3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ ∑ j ∈ Finset.range M,
      r j / (1+p.2-((j : ℝ)+1)*p.1)) (0, w) := by
    refine Finset.analyticAt_fun_sum _ fun j _ ↦ ?_
    have h0 : 1 + w - ((j : ℝ)+1) * 0 ≠ 0 := by rw [mul_zero, sub_zero]; exact hw1
    exact analyticAt_const.div (f3.sub (analyticAt_const.mul f1)) h0
  unfold scoreC
  exact (((analyticAt_const.mul ((analyticAt_const.div f2 hw.ne').sub
    (analyticAt_const.div f3 hw1))).sub (g1.mul (f1.div (f2.pow 2) (by simpa using hw.ne')))).add
    (g2.mul (f1.div (f3.pow 2) (by simpa using hw1)))).sub g3

/-- An analytic function that is `O(x^e)` along one null sequence is divisible by `x^e`. -/
private theorem divisible_of_sequence {g : ℝ → ℝ} (hg : AnalyticAt ℝ g 0) {e : ℕ} {C : ℝ}
    {x : ℕ → ℝ} (hx : Tendsto x atTop (𝓝 0)) (hx0 : ∀ᶠ i in atTop, x i ≠ 0)
    (hb : ∀ᶠ i in atTop, |g (x i)| ≤ C * |x i| ^ e) :
    ∃ q : ℝ → ℝ, AnalyticAt ℝ q 0 ∧ ∀ᶠ x in 𝓝 0, g x = x^e * q x := by
  by_cases h0 : ∀ᶠ x in 𝓝 0, g x = 0
  · exact ⟨fun _ ↦ 0, analyticAt_const, by filter_upwards [h0] with x hx; simp [hx]⟩
  · obtain ⟨m, q, hq, hq0, hgq⟩ := hg.exists_eventuallyEq_pow_smul_ne_zero_iff.mpr h0
    simp only [sub_zero, smul_eq_mul] at hgq
    by_cases hme : e ≤ m
    · refine ⟨fun x ↦ x^(m-e) * q x, (analyticAt_id.pow _).mul hq, ?_⟩
      filter_upwards [hgq] with x h
      rw [h, ← mul_assoc, ← pow_add, Nat.add_sub_cancel' hme]
    · exfalso
      push Not at hme
      have hq' : Tendsto (fun i ↦ |q (x i)|) atTop (𝓝 |q 0|) :=
        (hq.continuousAt.tendsto.comp hx).abs
      have hz : Tendsto (fun i ↦ C * |x i|^(e-m)) atTop (𝓝 0) := by
        have := (hx.abs.pow (e-m)).const_mul C
        simpa [Nat.sub_ne_zero_of_lt hme] using this
      have : |q 0| ≤ 0 := by
        refine le_of_tendsto_of_tendsto hq' hz ?_
        filter_upwards [hx.eventually hgq, hx0, hb] with i h1 h2 h3
        have hp : 0 < |x i|^m := by positivity
        rw [h1, abs_mul, abs_pow] at h3
        have : |x i|^e = |x i|^m * |x i|^(e-m) := by
          rw [← pow_add, Nat.add_sub_cancel' hme.le]
        rw [this] at h3
        refine le_of_mul_le_mul_left ?_ hp
        linarith
      exact hq0 (abs_nonpos_iff.mp this)

private theorem x_deriv_divisible {g q : ℝ → ℝ} {e : ℕ} (hq : AnalyticAt ℝ q 0)
    (h : ∀ᶠ x in 𝓝 0, g x = x ^ e * q x) :
    ∃ p : ℝ → ℝ, AnalyticAt ℝ p 0 ∧ ∀ᶠ x in 𝓝 0, x * deriv g x = x^e * p x := by
  refine ⟨fun x ↦ e * q x + x * deriv q x,
    (analyticAt_const.mul hq).add (analyticAt_id.mul hq.deriv), ?_⟩
  filter_upwards [h.eventually_nhds, hq.eventually_analyticAt] with x hx hqx
  have h1 : deriv g x = deriv (fun x ↦ x^e * q x) x := Filter.EventuallyEq.deriv_eq hx
  rw [h1, ((hasDerivAt_pow e x).fun_mul hqx.differentiableAt.hasDerivAt).deriv]
  rcases e with _ | e
  · simp
  · simp only [Nat.add_sub_cancel]; push_cast; ring

/-- The critical curve in `x = 1/b`, and the consequence of ties to order `e`. -/
private theorem critical_curve {w : ℝ} (hw : 0 < w) (hφ : AnalyticAt ℝ φ 0)
    (hμ : 0 < ∑ j ∈ Finset.range M, r j) (hwμ : w * ∑ j ∈ Finset.range M, r j = a)
    {N : ℕ → ℕ} {b : ℕ → ℝ} {Λ : ℕ → ℝ → ℝ} {F : ℝ}
    (hN : Tendsto N atTop atTop) (hb : Tendsto (fun i ↦ b i / N i) atTop (𝓝 w))
    (hle : ∀ i, ∀ t > 0, Λ (N i) t ≤ F) (heq : ∀ i, Λ (N i) (b i) = F) :
    ∃ W : ℝ → ℝ, AnalyticAt ℝ W 0 ∧ W 0 = w ∧
      (∀ᶠ x in 𝓝 0, scoreC a φ M r (x * W x) (W x) = 0) ∧
      ∀ e : ℕ, (∃ C η : ℝ, 0 < η ∧ ∀ᶠ n : ℕ in atTop, ∀ c, |c-w| ≤ η →
          |Λ n (c*n) - height a φ M r (1/n) c| ≤ C * (1/n)^e) →
        ∃ q : ℝ → ℝ, AnalyticAt ℝ q 0 ∧
          ∀ᶠ x in 𝓝 0, (x * W x) * scoreK φ M r (x * W x) (W x) = x^e * q x := by
  let S : ℝ × ℝ → ℝ := fun p ↦ scoreC a φ M r p.1 p.2
  have hS : AnalyticAt ℝ S (0, w) := scoreC_analytic hw hφ
  set μ := ∑ j ∈ Finset.range M, r j with hμd
  have hw1 : 0 < 1 + w := by linarith
  have hS0 (c : ℝ) : S (0, c) = a * (1/c - 1/(1+c)) - μ/(1+c) := by
    simp [S, scoreC, hμd, Finset.sum_div]
  have hSd : HasDerivAt (fun c ↦ S (0, c)) (-(μ/(w*(1+w)))) w := by
    have d1 : HasDerivAt (fun c : ℝ ↦ 1/c) (-(w^2)⁻¹) w := by
      simpa [one_div] using hasDerivAt_inv hw.ne'
    have d2 : HasDerivAt (fun c : ℝ ↦ 1/(1+c)) (-((1+w)^2)⁻¹) w := by
      have := ((hasDerivAt_id' w).const_add 1).fun_inv hw1.ne'
      simp only [one_div]
      refine this.congr_deriv ?_
      rw [neg_div, one_div]
    have d3 := ((d1.sub d2).const_mul a).sub (d2.const_mul μ)
    have e : (fun c ↦ S (0, c)) = fun c ↦ a * (1/c - 1/(1+c)) - μ * (1/(1+c)) := by
      funext c; rw [hS0]; ring
    rw [e]
    refine d3.congr_deriv ?_
    rw [← hwμ]; field_simp; ring
  have hneg : -(μ/(w*(1+w))) < 0 := neg_neg_of_pos (by positivity)
  let G : ℝ × ℝ → ℝ := fun p ↦ S (p.1*p.2, p.2)
  have hG : AnalyticAt ℝ G (0, w) :=
    AnalyticAt.comp_of_eq (g := S) (f := fun p : ℝ × ℝ ↦ (p.1*p.2, p.2)) hS
      ((analyticAt_fst.mul analyticAt_snd).prod analyticAt_snd) (by simp)
  have hGd : HasDerivAt (fun c ↦ G (0, c)) (-(μ/(w*(1+w)))) w := by
    simpa [G] using hSd
  obtain ⟨W, hW, hW0, hroot⟩ := CX1Analytic.implicit_second hG hGd hneg.ne
  have hG0 : G (0, w) = 0 := by
    change S (0*w, w) = 0
    rw [zero_mul, hS0, ← hwμ]; field_simp; ring
  rw [hG0] at hroot
  refine ⟨W, hW, hW0, hroot, fun e herr ↦ ?_⟩
  obtain ⟨C, η, hη, herr⟩ := herr
  -- a box on which the conditional score is strictly decreasing
  have hSc : ContinuousAt (fun p ↦ fderiv ℝ S p (0, 1)) (0, w) :=
    hS.fderiv.continuousAt.clm_apply continuousAt_const
  have hpart {p : ℝ × ℝ} (hp : DifferentiableAt ℝ S p) :
      HasDerivAt (fun c ↦ S (p.1, c)) (fderiv ℝ S p (0, 1)) p.2 := by
    have h1 : HasDerivAt (fun t : ℝ ↦ (p.1, t)) (0, 1) p.2 :=
      (hasDerivAt_const _ _).prodMk (hasDerivAt_id _)
    exact HasFDerivAt.comp_hasDerivAt (f := fun t : ℝ ↦ (p.1, t)) p.2 hp.hasFDerivAt h1
  have hval : fderiv ℝ S (0, w) (0, 1) = -(μ/(w*(1+w))) :=
    (hpart hS.differentiableAt).unique hSd
  have hSc0 : fderiv ℝ S (0, w) (0, 1) < 0 := by rw [hval]; exact hneg
  have hbox := ((hSc.tendsto.eventually_lt_const hSc0).and
    (hS.eventually_analyticAt)).and (good_eventually (M := M) hw hφ)
  obtain ⟨ε, hε, hball⟩ := Metric.eventually_nhds_iff.mp hbox
  have box {k c : ℝ} (hk : |k| < ε) (hc : |c-w| < ε) :
      (fderiv ℝ S (k, c) (0, 1) < 0 ∧ AnalyticAt ℝ S (k, c)) ∧ Good φ M k c := by
    apply hball (y := (k, c))
    rw [Prod.dist_eq]
    simpa [Real.dist_eq] using ⟨hk, hc⟩
  have localmax {k c₁ c : ℝ} (hk : |k| < ε) (h1 : |c₁-w| < ε) (hz : S (k, c₁) = 0)
      (hc : |c-w| < ε) : height a φ M r k c ≤ height a φ M r k c₁ := by
    have hconv : Convex ℝ (Ioo (w-ε) (w+ε)) := convex_Ioo _ _
    have mem {t : ℝ} : t ∈ Ioo (w-ε) (w+ε) ↔ |t-w| < ε := by
      rw [abs_lt, mem_Ioo]; constructor <;> rintro ⟨h, h'⟩ <;> constructor <;> linarith
    have santi : StrictAntiOn (fun t ↦ S (k, t)) (Ioo (w-ε) (w+ε)) := by
      refine strictAntiOn_of_deriv_neg hconv ?_ ?_
      · intro t ht
        exact (hpart (box hk (mem.mp ht)).1.2.differentiableAt).continuousAt.continuousWithinAt
      · rw [interior_Ioo]
        intro t ht
        have := box hk (mem.mp ht)
        rw [(hpart this.1.2.differentiableAt).deriv]
        exact this.1.1
    have hd {t : ℝ} (ht : t ∈ Ioo (w-ε) (w+ε)) :
        HasDerivAt (fun t ↦ height a φ M r k t) (S (k, t)) t := by
      have := height_hasDerivAt (a := a) (r := r) (hasDerivAt_const t k) (hasDerivAt_id t)
        (box hk (mem.mp ht)).2
      simpa [S] using this
    have m1 := mem.mpr h1
    have m2 := mem.mpr hc
    rcases le_total c c₁ with h | h
    · have sub : Icc c c₁ ⊆ Ioo (w-ε) (w+ε) := fun t ht ↦ ⟨m2.1.trans_le ht.1, ht.2.trans_lt m1.2⟩
      refine monotoneOn_of_deriv_nonneg (convex_Icc c c₁)
        (fun t ht ↦ (hd (sub ht)).continuousAt.continuousWithinAt)
        (fun t ht ↦ (hd (sub (interior_subset ht))).differentiableAt.differentiableWithinAt)
        (fun t ht ↦ ?_) (left_mem_Icc.mpr h) (right_mem_Icc.mpr h) h
      have ht' := interior_subset ht
      rw [(hd (sub ht')).deriv, ← hz]
      exact santi.antitoneOn (sub ht') m1 ht'.2
    · have sub : Icc c₁ c ⊆ Ioo (w-ε) (w+ε) := fun t ht ↦ ⟨m1.1.trans_le ht.1, ht.2.trans_lt m2.2⟩
      refine antitoneOn_of_deriv_nonpos (convex_Icc c₁ c)
        (fun t ht ↦ (hd (sub ht)).continuousAt.continuousWithinAt)
        (fun t ht ↦ (hd (sub (interior_subset ht))).differentiableAt.differentiableWithinAt)
        (fun t ht ↦ ?_) (left_mem_Icc.mpr h) (right_mem_Icc.mpr h) h
      have ht' := interior_subset ht
      rw [(hd (sub ht')).deriv, ← hz]
      exact santi.antitoneOn m1 (sub ht') ht'.1
  -- parameters on the curve with prescribed reciprocal integer size
  let u : ℝ → ℝ := fun x ↦ x * W x
  have hu : AnalyticAt ℝ u 0 := analyticAt_id.mul hW
  have hu' {x : ℝ} (hx : DifferentiableAt ℝ W x) : HasDerivAt u (W x + x * deriv W x) x := by
    simpa [u] using (hasDerivAt_id' x).fun_mul hx.hasDerivAt
  have hud : deriv u 0 = w := by rw [(hu' hW.differentiableAt).deriv]; simp [hW0]
  have hud0 : deriv u 0 ≠ 0 := by rw [hud]; exact hw.ne'
  have hu0 : u 0 = 0 := by simp [u]
  let ginv := hu.hasStrictDerivAt.localInverse u (deriv u 0) 0 hud0
  have hgi : ∀ᶠ y in 𝓝 0, u (ginv y) = y := by
    have := hu.hasStrictDerivAt.eventually_right_inverse hud0
    rwa [hu0] at this
  have hgc : Tendsto ginv (𝓝 0) (𝓝 0) := by
    have h1 : ContinuousAt ginv (u 0) :=
      (hu.hasStrictDerivAt.to_localInverse hud0).hasDerivAt.continuousAt
    have h2 : ginv (u 0) = 0 := HasStrictFDerivAt.localInverse_apply_image ..
    rw [hu0] at h1 h2
    simpa [ContinuousAt, h2] using h1
  let k : ℕ → ℝ := fun i ↦ 1/(N i : ℝ)
  have hk : Tendsto k atTop (𝓝 0) := tendsto_one_div_atTop_nhds_zero_nat.comp hN
  have hk0 : ∀ᶠ i in atTop, 0 < k i := by
    filter_upwards [hN.eventually_gt_atTop 0] with i hi
    have : (0 : ℝ) < N i := Nat.cast_pos.mpr hi
    exact one_div_pos.mpr this
  let x : ℕ → ℝ := fun i ↦ ginv (k i)
  have hx : Tendsto x atTop (𝓝 0) := hgc.comp hk
  have hxu : ∀ᶠ i in atTop, u (x i) = k i := hk.eventually hgi
  have hx0 : ∀ᶠ i in atTop, x i ≠ 0 := by
    filter_upwards [hxu, hk0] with i h1 h2 h3
    rw [h3, hu0] at h1; linarith
  have hWx : Tendsto (fun i ↦ W (x i)) atTop (𝓝 w) := by
    have := hW.continuousAt.tendsto.comp hx
    rwa [hW0] at this
  let V : ℝ → ℝ := fun x ↦ height a φ M r (u x) (W x)
  let δ := min ε η
  have hδ : 0 < δ := lt_min hε hη
  have near {f : ℕ → ℝ} (hf : Tendsto f atTop (𝓝 w)) : ∀ᶠ i in atTop, |f i - w| < δ := by
    simpa [Real.dist_eq] using (Metric.tendsto_nhds.mp hf) δ hδ
  have hbound : ∀ᶠ i in atTop, |V (x i) - F| ≤ (|C| * (2*w)^e) * |x i|^e := by
    have hksmall : ∀ᶠ i in atTop, |k i| < ε := by
      simpa [Real.dist_eq] using (Metric.tendsto_nhds.mp hk) ε hε
    filter_upwards [hxu, hk0, near hWx, near hb, hksmall, hN.eventually herr,
      hWx.eventually_lt_const (by linarith : w < 2*w), hWx.eventually_const_lt hw,
      hx.eventually hroot, hN.eventually_gt_atTop 0] with i h1 h2 h3 h4 h5 h6 h7 h8 h9 h10
    have hNi : (0 : ℝ) < N i := Nat.cast_pos.mpr h10
    have hz : S (k i, W (x i)) = 0 := by rw [← h1]; exact h9
    have e1 := h6 (W (x i)) (h3.le.trans (min_le_right _ _))
    have e2 := h6 (b i / N i) (h4.le.trans (min_le_right _ _))
    rw [div_mul_cancel₀ _ hNi.ne', heq i] at e2
    have e3 := hle i (W (x i) * N i) (mul_pos h8 hNi)
    have e4 := localmax h5 (h3.trans_le (min_le_left _ _)) hz (h4.trans_le (min_le_left _ _))
    have hV : V (x i) = height a φ M r (1/(N i : ℝ)) (W (x i)) := by
      change height a φ M r (u (x i)) _ = _; rw [h1]
    change height a φ M r (1/(N i : ℝ)) _ ≤ height a φ M r (1/(N i : ℝ)) _ at e4
    have hkx : (1/(N i : ℝ))^e ≤ (2*w)^e * |x i|^e := by
      rw [← mul_pow]
      refine pow_le_pow_left₀ h2.le ?_ e
      change k i ≤ _
      have hx' : k i = |x i| * W (x i) := by
        rw [← abs_of_pos h2, ← h1]; simp only [u]; rw [abs_mul, abs_of_pos h8]
      rw [hx', mul_comm]
      exact mul_le_mul_of_nonneg_right h7.le (abs_nonneg _)
    have hC : C * (1/(N i : ℝ))^e ≤ |C| * (2*w)^e * |x i|^e := by
      calc _ ≤ |C| * (1/(N i : ℝ))^e :=
            mul_le_mul_of_nonneg_right (le_abs_self C) (by positivity)
        _ ≤ |C| * ((2*w)^e * |x i|^e) := mul_le_mul_of_nonneg_left hkx (abs_nonneg _)
        _ = _ := by ring
    rw [hV, abs_le]
    have := abs_le.mp e1
    have := abs_le.mp e2
    constructor <;> linarith
  have hVd {t : ℝ} (h1 : DifferentiableAt ℝ W t) (h2 : Good φ M (u t) (W t))
      (h3 : S (u t, W t) = 0) :
      HasDerivAt V ((W t + t * deriv W t) * scoreK φ M r (u t) (W t)) t := by
    have := height_hasDerivAt (a := a) (r := r) (hu' h1) h1.hasDerivAt h2
    refine this.congr_deriv ?_
    change _ + _ * S (u t, W t) = _
    rw [h3]; ring
  have hVa : AnalyticAt ℝ V 0 := by
    have hh : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ height a φ M r p.1 p.2) (0, w) := by
      have f1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ p.1) (0, w) := analyticAt_fst
      have f2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ p.2) (0, w) := analyticAt_snd
      have f3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ 1 + p.2) (0, w) := analyticAt_const.add f2
      have g1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ φ (p.1/p.2)) (0, w) :=
        AnalyticAt.comp_of_eq (g := φ) (f := fun p : ℝ × ℝ ↦ p.1/p.2)
          hφ (f1.div f2 hw.ne') (by simp)
      have g2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ φ (p.1/(1+p.2))) (0, w) :=
        AnalyticAt.comp_of_eq (g := φ) (f := fun p : ℝ × ℝ ↦ p.1/(1+p.2))
          hφ (f1.div f3 hw1.ne') (by simp)
      have lg {f : ℝ × ℝ → ℝ} {p : ℝ × ℝ} (hf : AnalyticAt ℝ f p) (hp : 0 < f p) :
          AnalyticAt ℝ (fun p ↦ log (f p)) p :=
        AnalyticAt.comp_of_eq (analyticAt_log hp) hf rfl
      have l1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ log p.2) (0, w) := lg f2 hw
      have l2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ log (1+p.2)) (0, w) := lg f3 hw1
      have l3 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ ∑ j ∈ Finset.range M,
          r j * (log (1-j*p.1) - log (1+p.2-(j+1)*p.1))) (0, w) := by
        refine Finset.analyticAt_fun_sum _ fun j _ ↦ analyticAt_const.mul ?_
        have m1 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ 1-(j : ℝ)*p.1) (0, w) :=
          analyticAt_const.sub (analyticAt_const.mul f1)
        have m2 : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ 1+p.2-((j : ℝ)+1)*p.1) (0, w) :=
          f3.sub (analyticAt_const.mul f1)
        exact (lg m1 (by simp)).sub (lg m2 (by simpa using hw1))
      unfold height
      exact (((analyticAt_const.mul (l1.sub l2)).add g1).sub g2).add l3
    exact AnalyticAt.comp_of_eq (g := fun p : ℝ × ℝ ↦ height a φ M r p.1 p.2)
      (f := fun x ↦ (u x, W x)) hh (hu.prod hW) (by simp [hu0, hW0])
  obtain ⟨q, hq, hqe⟩ := divisible_of_sequence (g := fun x ↦ V x - F)
    (hVa.sub analyticAt_const) hx hx0 hbound
  obtain ⟨p, hp, hpe⟩ := x_deriv_divisible hq hqe
  have hda : AnalyticAt ℝ (fun x ↦ W x + x * deriv W x) 0 := hW.add (analyticAt_id.mul hW.deriv)
  have hd0 : W 0 + 0 * deriv W 0 ≠ 0 := by simp [hW0, hw.ne']
  refine ⟨fun x ↦ W x * (p x / (W x + x * deriv W x)), hW.mul (hp.div hda hd0), ?_⟩
  have hgood : ∀ᶠ x in 𝓝 0, Good φ M (u x) (W x) := by
    have h1 : Tendsto (fun x ↦ (u x, W x)) (𝓝 0) (𝓝 (0, w)) := by
      have := (hu.continuousAt.prodMk hW.continuousAt)
      simpa [ContinuousAt, hu0, hW0] using this
    exact h1.eventually (good_eventually hw hφ)
  filter_upwards [hpe, hgood, hroot, hW.eventually_analyticAt,
    hda.continuousAt.eventually_ne hd0] with x h1 h2 h3 h4 h5
  have h6 : deriv (fun x ↦ V x - F) x = _ := ((hVd h4.differentiableAt h2 h3).sub_const F).deriv
  rw [h6] at h1
  change (x * W x) * scoreK φ M r (u x) (W x) = _
  have : x * scoreK φ M r (u x) (W x) = x^e * p x / (W x + x * deriv W x) := by
    rw [eq_div_iff h5, ← h1]; ring
  calc _ = W x * (x * scoreK φ M r (u x) (W x)) := by ring
    _ = _ := by rw [this]; ring

end Curve

section Truncated

open Polynomial

/-- Weighted coefficient norm modulo `X^e`. -/
private noncomputable def tn (e : ℕ) (ρ : ℝ) (p : ℝ[X]) : ℝ :=
  ∑ m ∈ Finset.range e, |p.coeff m| * ρ^m

variable {e : ℕ} {ρ : ℝ}

private theorem tn_nonneg (hρ : 0 ≤ ρ) (p : ℝ[X]) : 0 ≤ tn e ρ p :=
  Finset.sum_nonneg fun _ _ ↦ by positivity

private theorem tn_add (hρ : 0 ≤ ρ) (p q : ℝ[X]) : tn e ρ (p+q) ≤ tn e ρ p + tn e ρ q := by
  unfold tn
  rw [← Finset.sum_add_distrib]
  refine Finset.sum_le_sum fun m _ ↦ ?_
  rw [← add_mul, coeff_add]
  exact mul_le_mul_of_nonneg_right (abs_add_le _ _) (by positivity)

private theorem tn_neg (p : ℝ[X]) : tn e ρ (-p) = tn e ρ p := by simp [tn]

private theorem tn_sub (hρ : 0 ≤ ρ) (p q : ℝ[X]) : tn e ρ (p-q) ≤ tn e ρ p + tn e ρ q := by
  rw [sub_eq_add_neg, ← tn_neg q]; exact tn_add hρ _ _

private theorem tn_sum (hρ : 0 ≤ ρ) {ι : Type*} (s : Finset ι) (p : ι → ℝ[X]) :
    tn e ρ (∑ i ∈ s, p i) ≤ ∑ i ∈ s, tn e ρ (p i) := by
  classical
  induction s using Finset.induction_on with
  | empty => simp [tn]
  | insert i s hi ih =>
    rw [Finset.sum_insert hi, Finset.sum_insert hi]
    exact (tn_add hρ _ _).trans (by linarith)

private theorem tn_C_mul (c : ℝ) (p : ℝ[X]) : tn e ρ (C c * p) = |c| * tn e ρ p := by
  simp only [tn, coeff_C_mul, abs_mul, Finset.mul_sum, mul_assoc]

private theorem tn_mul (hρ : 0 ≤ ρ) (p q : ℝ[X]) : tn e ρ (p*q) ≤ tn e ρ p * tn e ρ q := by
  unfold tn
  rw [Finset.sum_mul_sum, ← Finset.sum_product']
  calc _ ≤ ∑ m ∈ Finset.range e, ∑ kl ∈ Finset.antidiagonal m,
        (|p.coeff kl.1| * ρ^kl.1) * (|q.coeff kl.2| * ρ^kl.2) := by
        refine Finset.sum_le_sum fun m _ ↦ ?_
        rw [coeff_mul]
        refine (mul_le_mul_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) (by positivity)).trans ?_
        rw [Finset.sum_mul]
        refine Finset.sum_le_sum fun kl hkl ↦ le_of_eq ?_
        rw [abs_mul, ← Finset.mem_antidiagonal.mp hkl, pow_add]; ring
    _ = ∑ x ∈ (Finset.range e).sigma fun m ↦ Finset.antidiagonal m,
        (|p.coeff x.2.1| * ρ^x.2.1) * (|q.coeff x.2.2| * ρ^x.2.2) := by
        rw [Finset.sum_sigma]
    _ = ∑ y ∈ ((Finset.range e).sigma fun m ↦ Finset.antidiagonal m).image Sigma.snd,
        (|p.coeff y.1| * ρ^y.1) * (|q.coeff y.2| * ρ^y.2) := by
        rw [Finset.sum_image]
        rintro ⟨m, k⟩ hx ⟨m', k'⟩ hx' h
        simp only [Finset.coe_sigma, Set.mem_sigma_iff, Finset.mem_coe,
          Finset.mem_antidiagonal] at hx hx'
        simp only at h
        subst h
        have : m = m' := hx.2.symm.trans hx'.2
        subst this; rfl
    _ ≤ _ := by
        refine Finset.sum_le_sum_of_subset_of_nonneg ?_ fun _ _ _ ↦ by positivity
        rintro ⟨i, j⟩ h
        simp only [Finset.mem_image, Finset.mem_sigma, Finset.mem_range, Finset.mem_antidiagonal,
          Finset.mem_product] at h ⊢
        obtain ⟨⟨m, k⟩, ⟨hm, hk⟩, hh⟩ := h
        simp only at hh hk hm
        subst hh
        simp only at hk
        omega

private theorem tn_congr {p q : ℝ[X]} (h : X ^ e ∣ p - q) : tn e ρ p = tn e ρ q := by
  refine Finset.sum_congr rfl fun m hm ↦ ?_
  have := X_pow_dvd_iff.mp h m (Finset.mem_range.mp hm)
  rw [coeff_sub, sub_eq_zero] at this
  rw [this]

private theorem tn_C (he : 0 < e) (c : ℝ) : tn e ρ (C c) = |c| := by
  unfold tn
  rw [Finset.sum_eq_single 0]
  · simp
  · intro m _ hm; simp [coeff_C, hm]
  · intro h; exact absurd (Finset.mem_range.mpr he) h

private theorem tn_one (he : 0 < e) : tn e ρ 1 = 1 := by
  have := tn_C (ρ := ρ) he 1
  simpa using this

private theorem tn_X (hρ : 0 ≤ ρ) : tn e ρ X ≤ ρ := by
  unfold tn
  have : ∀ m ∈ Finset.range e, |(X : ℝ[X]).coeff m| * ρ^m = if m = 1 then ρ else 0 := by
    intro m _
    rw [coeff_X]
    by_cases hm : m = 1
    · subst hm; simp
    · simp [hm, Ne.symm hm]
  rw [Finset.sum_congr rfl this, Finset.sum_ite_eq']
  split <;> simp [hρ]

private theorem tn_pow (he : 0 < e) (hρ : 0 ≤ ρ) (p : ℝ[X]) (m : ℕ) :
    tn e ρ (p^m) ≤ tn e ρ p^m := by
  induction m with
  | zero => simp [tn_one he]
  | succ m ih =>
    rw [pow_succ, pow_succ]
    exact (tn_mul hρ _ _).trans (mul_le_mul_of_nonneg_right ih (tn_nonneg hρ _))

private theorem tn_continuous (p : ℝ[X]) : Continuous (fun ρ ↦ tn e ρ p) := by
  unfold tn
  exact continuous_finsetSum _ fun m _ ↦ continuous_const.mul (continuous_pow m)

private theorem tn_zero {p : ℝ[X]} (hp : p.coeff 0 = 0) : tn e 0 p = 0 := by
  refine Finset.sum_eq_zero fun m _ ↦ ?_
  rcases eq_or_ne m 0 with rfl | hm
  · simp [hp]
  · simp [zero_pow hm]

private theorem coeff_le_tn (hρ : 0 ≤ ρ) (p : ℝ[X]) {m : ℕ} (hm : m < e) :
    |p.coeff m| * ρ^m ≤ tn e ρ p :=
  Finset.single_le_sum (f := fun m ↦ |p.coeff m| * ρ^m) (fun _ _ ↦ by positivity)
    (Finset.mem_range.mpr hm)

private theorem tn_inverse (he : 0 < e) (hρ : 0 ≤ ρ) {M : ℕ} {L c : ℝ} {G T : ℝ[X]}
    (hL : 0 ≤ L) (hc0 : 0 ≤ c) (hc : c ≤ M) (hG : tn e ρ G ≤ L) (hMLρ : (M : ℝ) * L * ρ ≤ 1 / 2)
    (hT : X ^ e ∣ T * (1 - C c * X * G) - 1) : tn e ρ (T - 1) ≤ 2 * M * L * ρ := by
  have hML0 : 0 ≤ (M : ℝ) * L * ρ := by positivity
  have h1 : tn e ρ (T - 1) = tn e ρ (C c * (X * (G * T))) := by
    apply tn_congr
    convert! hT using 1; ring
  have h2 : tn e ρ T ≤ 1 + tn e ρ (T-1) := by
    calc tn e ρ T = tn e ρ (1 + (T-1)) := by congr 1; ring
      _ ≤ _ := by rw [← tn_one (ρ := ρ) he]; exact tn_add hρ _ _
  have h3 : tn e ρ (C c * (X * (G * T))) ≤ M * (ρ * (L * tn e ρ T)) := by
    rw [tn_C_mul, abs_of_nonneg hc0]
    have t0 := tn_nonneg (e := e) hρ T
    have g0 := tn_nonneg (e := e) hρ G
    refine mul_le_mul hc ?_ (tn_nonneg hρ _) (hc0.trans hc)
    refine (tn_mul hρ _ _).trans ?_
    refine mul_le_mul (tn_X hρ) ?_ (tn_nonneg hρ _) hρ
    exact (tn_mul hρ _ _).trans (mul_le_mul_of_nonneg_right hG t0)
  have t0 := tn_nonneg (e := e) hρ (T-1)
  have h4 : tn e ρ (T-1) ≤ (M*L*ρ) * (1 + tn e ρ (T-1)) := by
    calc _ ≤ M * (ρ * (L * tn e ρ T)) := h1.le.trans h3
      _ = (M*L*ρ) * tn e ρ T := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_left h2 hML0
  nlinarith

private theorem tn_ratio (hρ : 0 ≤ ρ) {w₀ : ℝ} (hw₀ : 0 < w₀) {w H : ℝ[X]}
    (hB : tn e ρ (w - C w₀) ≤ 1 / 2) (hH : X ^ e ∣ H * (1 + w) - w) :
    tn e ρ (H - C (w₀/(1+w₀))) ≤ 2 * tn e ρ (w - C w₀) := by
  have h1w : 0 < 1 + w₀ := by linarith
  set θ := w₀/(1+w₀) with hθ
  set B := tn e ρ (w - C w₀) with hBd
  have hB0 : 0 ≤ B := tn_nonneg hρ _
  set h := tn e ρ (H - C θ) with hhd
  have h0 : 0 ≤ h := tn_nonneg hρ _
  have h1 : tn e ρ (C (1+w₀) * (H - C θ)) =
      tn e ρ (C (1/(1+w₀)) * (w - C w₀) - (H - C θ) * (w - C w₀)) := by
    apply tn_congr
    have k1 : θ * (1+w₀) = w₀ := div_mul_cancel₀ _ h1w.ne'
    have k2 : 1/(1+w₀) = 1 - θ := by rw [hθ]; field_simp; ring
    have : C (1+w₀) * (H - C θ) - (C (1/(1+w₀)) * (w - C w₀) - (H - C θ) * (w - C w₀)) =
        H*(1+w) - w := by
      have k3 : (C θ : ℝ[X]) * (1 + C w₀) = C w₀ := by
        rw [← C_1, ← C_add, ← C_mul, k1]
      rw [k2]
      simp only [C_add, C_sub, C_1]
      linear_combination (-1 : ℝ[X]) * k3
    rw [this]; exact hH
  rw [tn_C_mul, abs_of_pos h1w] at h1
  have h2 : (1+w₀) * h ≤ 1/(1+w₀) * B + h * B := by
    rw [h1]
    refine (tn_sub hρ _ _).trans (add_le_add ?_ (tn_mul hρ _ _))
    rw [tn_C_mul, abs_of_pos (by positivity)]
  have h3 : 1/(1+w₀) ≤ 1 := (div_le_one h1w).mpr (by linarith)
  have h4 : 1/(1+w₀) * B ≤ B := mul_le_of_le_one_left hB0 h3
  have h5 : h * B ≤ h * (1/2) := mul_le_mul_of_nonneg_left hB h0
  nlinarith

private theorem weighted_sum_le {M : ℕ} {r : ℕ → ℝ} (hr : ∀ j, 0 ≤ r j ∧ r j ≤ 1) (y : ℕ → ℝ)
    (c : ℝ) (hy : ∀ j ∈ Finset.range M, 0 ≤ y j ∧ y j ≤ c) :
    ∑ j ∈ Finset.range M, r j * y j ≤ M * c := by
  calc _ ≤ ∑ j ∈ Finset.range M, c := Finset.sum_le_sum fun j hj ↦
        (mul_le_of_le_one_left (hy j hj).1 (hr j).2).trans (hy j hj).2
    _ = _ := by simp

private theorem tn_difference (he : 0 < e) (hρ : 0 ≤ ρ) {M : ℕ} {r : ℕ → ℝ}
    (hr : ∀ j, 0 ≤ r j ∧ r j ≤ 1) {a θ' L : ℝ} {f H : ℝ[X]} {Y Z : ℕ → ℝ[X]}
    (hf0 : f.coeff 0 = a) (hθ'0 : 0 < θ') (hθ' : θ' ≤ 1) (hHθ : tn e ρ H ≤ θ')
    (hYb : ∀ j ∈ Finset.range M, tn e ρ (Y j - 1) ≤ 2 * M * L * ρ)
    (hZb : ∀ j ∈ Finset.range M, tn e ρ (Z j - 1) ≤ 2 * M * L * ρ)
    (hI : X ^ e ∣ (∑ m ∈ Finset.range e, C (f.coeff m) * (X * H) ^ m) - f +
        ∑ j ∈ Finset.range M, C (r j) * (Z j - Y j)) :
    tn e ρ (f - C a) ≤ θ' * tn e ρ (f - C a) + M * (2*M*L*ρ + 2*M*L*ρ) := by
  set A := tn e ρ (f - C a) with hA
  have h1 : A = tn e ρ ((∑ m ∈ Finset.range e \ {0}, C (f.coeff m) * (X * H)^m) +
      ∑ j ∈ Finset.range M, C (r j) * ((Z j - 1) - (Y j - 1))) := by
    apply tn_congr
    have h2 : ∑ m ∈ Finset.range e, C (f.coeff m) * (X * H)^m =
        (∑ m ∈ Finset.range e \ {0}, C (f.coeff m) * (X * H)^m) + C a := by
      rw [← Finset.sum_sdiff (Finset.singleton_subset_iff.mpr (Finset.mem_range.mpr he))]
      simp [hf0]
    rw [h2] at hI
    have := (dvd_neg (α := ℝ[X])).mpr hI
    convert! this using 1
    have h3 : ∀ j, C (r j) * ((Z j - 1) - (Y j - 1)) = C (r j) * (Z j - Y j) := fun j ↦ by ring
    simp only [h3]; ring
  have h4 : ∑ m ∈ Finset.range e \ {0}, |f.coeff m| * ρ^m = A := by
    rw [hA, tn, ← Finset.sum_sdiff (Finset.singleton_subset_iff.mpr (Finset.mem_range.mpr he))]
    simp only [Finset.sum_singleton, coeff_sub, coeff_C_zero, hf0, sub_self, abs_zero, zero_mul,
      add_zero]
    refine Finset.sum_congr rfl fun m hm ↦ ?_
    have : m ≠ 0 := by simpa using (Finset.mem_sdiff.mp hm).2
    simp [coeff_C, this]
  nth_rewrite 1 [h1]
  refine (tn_add hρ _ _).trans (add_le_add ?_ ?_)
  · refine (tn_sum hρ _ _).trans ?_
    rw [← h4, Finset.mul_sum]
    refine Finset.sum_le_sum fun m hm ↦ ?_
    have hm0 : m ≠ 0 := by simpa using (Finset.mem_sdiff.mp hm).2
    rw [tn_C_mul, mul_pow]
    have p1 : tn e ρ (X^m * H^m) ≤ ρ^m * θ'^m := by
      refine (tn_mul hρ _ _).trans ?_
      have u1 := (tn_pow (e := e) he hρ X m).trans
        (pow_le_pow_left₀ (tn_nonneg hρ _) (tn_X hρ) m)
      have u2 := (tn_pow (e := e) he hρ H m).trans
        (pow_le_pow_left₀ (tn_nonneg hρ _) hHθ m)
      exact mul_le_mul u1 u2 (tn_nonneg hρ _) (by positivity)
    have p2 : θ'^m ≤ θ' := pow_le_of_le_one hθ'0.le hθ' hm0
    calc _ ≤ |f.coeff m| * (ρ^m * θ'^m) := mul_le_mul_of_nonneg_left p1 (abs_nonneg _)
      _ ≤ |f.coeff m| * (ρ^m * θ') := by gcongr
      _ = _ := by ring
  · refine (tn_sum hρ _ _).trans ?_
    simp only [tn_C_mul, abs_of_nonneg (hr _).1]
    refine weighted_sum_le hr _ _ fun j hj ↦ ⟨tn_nonneg hρ _, ?_⟩
    exact (tn_sub hρ _ _).trans (add_le_add (hZb j hj) (hYb j hj))

private theorem tn_linear (hρ : 0 ≤ ρ) {M : ℕ} {r : ℕ → ℝ}
    (hr : ∀ j, 0 ≤ r j ∧ r j ≤ 1) (hμ : 0 < ∑ j ∈ Finset.range M, r j) {a w₀ L : ℝ}
    (hwμ : w₀ * ∑ j ∈ Finset.range M, r j = a) {f w : ℝ[X]} {Y : ℕ → ℝ[X]}
    (hL : 0 ≤ L) (hwL : tn e ρ w ≤ L)
    (hYb : ∀ j ∈ Finset.range M, tn e ρ (Y j - 1) ≤ 2 * M * L * ρ)
    (hIII : X ^ e ∣ f - w * ∑ j ∈ Finset.range M, C (r j) * Y j) :
    (∑ j ∈ Finset.range M, r j) * tn e ρ (w - C w₀) ≤
      tn e ρ (f - C a) + L * (M * (2*M*L*ρ)) := by
  set μ := ∑ j ∈ Finset.range M, r j with hμd
  have h1 : tn e ρ (C μ * (w - C w₀)) =
      tn e ρ ((f - C a) - w * ∑ j ∈ Finset.range M, C (r j) * (Y j - 1)) := by
    apply tn_congr
    have := (dvd_neg (α := ℝ[X])).mpr hIII
    convert! this using 1
    have h2 : ∑ j ∈ Finset.range M, C (r j) * (Y j - 1) =
        (∑ j ∈ Finset.range M, C (r j) * Y j) - C μ := by
      rw [hμd, map_sum, ← Finset.sum_sub_distrib]
      exact Finset.sum_congr rfl fun j _ ↦ by ring
    rw [h2, ← hwμ, C_mul]; ring
  rw [tn_C_mul, abs_of_pos hμ] at h1
  rw [h1]
  refine (tn_sub hρ _ _).trans (add_le_add le_rfl ((tn_mul hρ _ _).trans ?_))
  refine mul_le_mul hwL ?_ (tn_nonneg hρ _) hL
  refine (tn_sum hρ _ _).trans ?_
  simp only [tn_C_mul, abs_of_nonneg (hr _).1]
  exact weighted_sum_le hr _ _ fun j hj ↦ ⟨tn_nonneg hρ _, hYb j hj⟩

/-- Uniform coefficient estimate for truncated solutions of the two stationary equations. -/
private theorem uniform_coefficients {a w₀ : ℝ} (ha : 0 < a) (hw₀ : 0 < w₀) {M : ℕ} {r : ℕ → ℝ}
    (hr : ∀ j, 0 ≤ r j ∧ r j ≤ 1) (hμ : 0 < ∑ j ∈ Finset.range M, r j)
    (hwμ : w₀ * ∑ j ∈ Finset.range M, r j = a) :
    ∃ ρ > 0, ∃ K : ℝ, ∀ e > 0, ∀ (f w H : ℝ[X]) (Y Z : ℕ → ℝ[X]),
      f.coeff 0 = a → w.coeff 0 = w₀ →
      X^e ∣ H*(1+w) - w →
      (∀ j ∈ Finset.range M, X^e ∣ Y j * (1 - C (j : ℝ) * X * w) - 1) →
      (∀ j ∈ Finset.range M, X^e ∣ Z j * (1 - C ((j : ℝ)+1) * X * H) - 1) →
      X^e ∣ f - w * ∑ j ∈ Finset.range M, C (r j) * Y j →
      X^e ∣ (∑ m ∈ Finset.range e, C (f.coeff m) * (X * H)^m) - f +
        ∑ j ∈ Finset.range M, C (r j) * (Z j - Y j) →
      ∀ m < e, |f.coeff m| * ρ^m ≤ K := by
  set μ := ∑ j ∈ Finset.range M, r j with hμd
  let θ := w₀/(1+w₀)
  have h1w : 0 < 1 + w₀ := by linarith
  have hθ0 : 0 < θ := by positivity
  have hθ1 : θ < 1 := (div_lt_one h1w).mpr (by linarith)
  let θ' := (1+θ)/2
  have hθ' : θ' < 1 := by dsimp [θ']; linarith
  have hθ'0 : 0 < θ' := by dsimp [θ']; linarith
  let ε := min (1/2) ((1-θ)/4)
  have hε : 0 < ε := lt_min (by norm_num) (by linarith)
  have hε1 : ε ≤ 1/2 := min_le_left _ _
  have hε2 : ε ≤ (1-θ)/4 := min_le_right _ _
  let L := w₀ + 1
  have hL : 1 ≤ L := by dsimp [L]; linarith
  let Q1 := (M : ℝ) * (2*M*L + 2*M*L) / (1-θ')
  have hQ1 : 0 ≤ Q1 := div_nonneg (by positivity) (by linarith)
  let Q2 := (Q1 + L * (M * (2*M*L))) / μ
  have hQ2 : 0 ≤ Q2 := by positivity
  let ρ₀ := min 1 (min (1/(2*(M*L)+1)) (ε/(Q2+1)))
  have hρ₀ : 0 < ρ₀ := lt_min one_pos (lt_min (by positivity) (by positivity))
  refine ⟨ρ₀, hρ₀, a + Q1, ?_⟩
  intro e he f w H Y Z hf0 hw0 hH hY hZ hIII hI
  have step (ρ : ℝ) (hρ : 0 ≤ ρ) (hρ' : ρ ≤ ρ₀) (hB : tn e ρ (w - C w₀) ≤ ε) :
      tn e ρ (f - C a) ≤ ρ * Q1 ∧ tn e ρ (w - C w₀) ≤ ρ * Q2 := by
    set A := tn e ρ (f - C a) with hA
    set B := tn e ρ (w - C w₀) with hBd
    have hA0 : 0 ≤ A := tn_nonneg hρ _
    have hB0 : 0 ≤ B := tn_nonneg hρ _
    have hMLρ : (M : ℝ) * L * ρ ≤ 1/2 := by
      have h1 := hρ'.trans ((min_le_right _ _).trans (min_le_left _ _))
      rw [le_div_iff₀ (by positivity)] at h1
      nlinarith
    have hML0 : 0 ≤ (M : ℝ) * L * ρ := by positivity
    have hwL : tn e ρ w ≤ L := by
      calc tn e ρ w = tn e ρ (C w₀ + (w - C w₀)) := by congr 1; ring
        _ ≤ |w₀| + B := by rw [← tn_C (ρ := ρ) he w₀]; exact tn_add hρ _ _
        _ ≤ L := by rw [abs_of_pos hw₀]; dsimp [L]; linarith
    have inv {c : ℝ} {G T : ℝ[X]} (hc0 : 0 ≤ c) (hc : c ≤ M) (hG : tn e ρ G ≤ L)
        (hT : X^e ∣ T * (1 - C c * X * G) - 1) : tn e ρ (T - 1) ≤ 2*M*L*ρ :=
      tn_inverse he hρ (by linarith) hc0 hc hG hMLρ hT
    have hh : tn e ρ (H - C θ) ≤ 2*B := tn_ratio hρ hw₀ (hB.trans hε1) hH
    have hHθ : tn e ρ H ≤ θ' := by
      calc tn e ρ H = tn e ρ (C θ + (H - C θ)) := by congr 1; ring
        _ ≤ |θ| + 2*B := by
          refine (tn_add hρ _ _).trans ?_
          rw [tn_C he]; linarith
        _ ≤ θ' := by rw [abs_of_pos hθ0]; dsimp [θ']; linarith
    have hHL : tn e ρ H ≤ L := hHθ.trans (hθ'.le.trans hL)
    have hYb : ∀ j ∈ Finset.range M, tn e ρ (Y j - 1) ≤ 2*M*L*ρ := fun j hj ↦
      inv (Nat.cast_nonneg j) (by exact_mod_cast (Finset.mem_range.mp hj).le) hwL (hY j hj)
    have hZb : ∀ j ∈ Finset.range M, tn e ρ (Z j - 1) ≤ 2*M*L*ρ := fun j hj ↦
      inv (by positivity) (by exact_mod_cast (Finset.mem_range.mp hj)) hHL (hZ j hj)
    -- the difference equation
    have hAb := tn_difference he hρ hr hf0 hθ'0 hθ'.le hHθ hYb hZb hI
    have hAfin : A ≤ ρ * Q1 := by
      have : A * (1-θ') ≤ ρ * (M * (2*M*L + 2*M*L)) := by linear_combination hAb
      calc A ≤ ρ * (M * (2*M*L + 2*M*L)) / (1-θ') := (le_div_iff₀ (by linarith)).mpr this
        _ = _ := by dsimp [Q1]; ring
    refine ⟨hAfin, ?_⟩
    have hBb := tn_linear hρ hr hμ hwμ (by linarith) hwL hYb hIII
    have : B * μ ≤ ρ * (Q1 + L * (M * (2*M*L))) := by linear_combination hBb + hAfin
    calc B ≤ ρ * (Q1 + L * (M * (2*M*L))) / μ := (le_div_iff₀ hμ).mpr this
      _ = _ := by dsimp [Q2]; ring
  have strict (ρ : ℝ) (hρ : 0 ≤ ρ) (hρ' : ρ ≤ ρ₀) (hB : tn e ρ (w - C w₀) ≤ ε) :
      tn e ρ (w - C w₀) < ε := by
    refine (step ρ hρ hρ' hB).2.trans_lt ?_
    have h1 := hρ'.trans ((min_le_right _ _).trans (min_le_right _ _))
    rw [le_div_iff₀ (by positivity)] at h1
    rcases hρ.eq_or_lt with h | h
    · rw [← h, zero_mul]; exact hε
    · nlinarith
  have hend : tn e ρ₀ (w - C w₀) ≤ ε := by
    by_contra! hcon
    have hcont : ContinuousOn (fun ρ ↦ tn e ρ (w - C w₀)) (Icc 0 ρ₀) :=
      (tn_continuous _).continuousOn
    have h0 : tn e 0 (w - C w₀) = 0 := tn_zero (by simp [hw0])
    obtain ⟨ρ, hρ, hρe⟩ := intermediate_value_Icc hρ₀.le hcont
      (show ε ∈ Icc (tn e 0 (w - C w₀)) (tn e ρ₀ (w - C w₀)) from
        ⟨by rw [h0]; exact hε.le, hcon.le⟩)
    simp only at hρe
    exact (strict ρ hρ.1 hρ.2 hρe.le).ne hρe
  intro m hm
  have hA := (step ρ₀ hρ₀.le le_rfl hend).1
  have hA' : tn e ρ₀ f ≤ a + Q1 := by
    calc tn e ρ₀ f = tn e ρ₀ (C a + (f - C a)) := by congr 1; ring
      _ ≤ a + ρ₀ * Q1 := by
        refine (tn_add hρ₀.le _ _).trans ?_
        rw [tn_C he, abs_of_pos ha]; linarith
      _ ≤ _ := by
        have : ρ₀ ≤ 1 := min_le_left _ _
        nlinarith
  exact (coeff_le_tn hρ₀.le f hm).trans hA'

end Truncated

section Transfer

open Polynomial in
/-- `g` agrees with the polynomial `p` up to an analytic multiple of `x^e`. -/
private def Rep (e : ℕ) (g : ℝ → ℝ) (p : ℝ[X]) : Prop :=
  ∃ q : ℝ → ℝ, AnalyticAt ℝ q 0 ∧ ∀ᶠ x in 𝓝 0, g x = p.eval x + x^e * q x

open Polynomial

variable {e : ℕ} {g h : ℝ → ℝ} {p q : ℝ[X]}

private theorem poly_analytic (p : ℝ[X]) (x : ℝ) : AnalyticAt ℝ (fun x ↦ p.eval x) x := by
  induction p using Polynomial.induction_on' with
  | add p q hp hq => simpa only [eval_add] using hp.fun_add hq
  | monomial n a =>
    simp only [eval_monomial]
    exact analyticAt_const.mul (analyticAt_id.pow n)

private theorem rep_exists (hg : AnalyticAt ℝ g 0) (e : ℕ) : ∃ p, Rep e g p := by
  induction e generalizing g with
  | zero => exact ⟨0, g, hg, by simp⟩
  | succ e ih =>
    have hd : AnalyticAt ℝ (dslope g 0) 0 := by
      obtain ⟨s, hs⟩ := hg
      exact ⟨_, hs.dslope_fslope⟩
    obtain ⟨p, q, hq, h⟩ := ih hd
    refine ⟨C (g 0) + X * p, q, hq, ?_⟩
    filter_upwards [h] with x hx
    have h1 := sub_smul_dslope g 0 x
    rw [smul_eq_mul, sub_zero, hx] at h1
    simp only [eval_add, eval_C, eval_mul, eval_X]
    rw [pow_succ]; linarith

private theorem Rep.congr (hg : Rep e g p) (hh : ∀ᶠ x in 𝓝 0, h x = g x) : Rep e h p := by
  obtain ⟨q, hq, H⟩ := hg
  exact ⟨q, hq, by filter_upwards [H, hh] with x h1 h2; rw [h2, h1]⟩

private theorem Rep.add (hg : Rep e g p) (hh : Rep e h q) : Rep e (fun x ↦ g x + h x) (p+q) := by
  obtain ⟨u, hu, H⟩ := hg
  obtain ⟨v, hv, K⟩ := hh
  refine ⟨fun x ↦ u x + v x, hu.add hv, ?_⟩
  filter_upwards [H, K] with x h1 h2
  rw [h1, h2, eval_add]; ring

private theorem Rep.mul (hg : Rep e g p) (hh : Rep e h q) : Rep e (fun x ↦ g x * h x) (p*q) := by
  obtain ⟨u, hu, H⟩ := hg
  obtain ⟨v, hv, K⟩ := hh
  refine ⟨fun x ↦ u x * q.eval x + p.eval x * v x + x^e * (u x * v x),
    ((hu.mul (poly_analytic q 0)).add ((poly_analytic p 0).mul hv)).add
      ((analyticAt_id.pow e).mul (hu.mul hv)), ?_⟩
  filter_upwards [H, K] with x h1 h2
  rw [h1, h2, eval_mul]; ring

private theorem rep_poly (p : ℝ[X]) : Rep e (fun x ↦ p.eval x) p :=
  ⟨fun _ ↦ 0, analyticAt_const, by simp⟩

private theorem rep_const (c : ℝ) : Rep e (fun _ ↦ c) (C c) :=
  ⟨fun _ ↦ 0, analyticAt_const, by simp⟩

private theorem rep_id : Rep e (fun x ↦ x) X :=
  ⟨fun _ ↦ 0, analyticAt_const, by simp⟩

private theorem Rep.sub (hg : Rep e g p) (hh : Rep e h q) : Rep e (fun x ↦ g x - h x) (p-q) := by
  have := hg.add ((rep_const (-1)).mul hh)
  convert! this using 1
  · funext x; ring
  · simp [sub_eq_add_neg]

private theorem Rep.sum {ι : Type*} (s : Finset ι) {g : ι → ℝ → ℝ} {p : ι → ℝ[X]}
    (h : ∀ i ∈ s, Rep e (g i) (p i)) : Rep e (fun x ↦ ∑ i ∈ s, g i x) (∑ i ∈ s, p i) := by
  classical
  induction s using Finset.induction_on with
  | empty => simpa using rep_const (e := e) 0
  | insert i s hi ih =>
    simp only [Finset.sum_insert hi]
    exact (h i (Finset.mem_insert_self _ _)).add
      (ih fun j hj ↦ h j (Finset.mem_insert_of_mem hj))

private theorem Rep.pow (hg : Rep e g p) (m : ℕ) : Rep e (fun x ↦ g x^m) (p^m) := by
  induction m with
  | zero => simpa using rep_const (e := e) 1
  | succ m ih => simpa only [pow_succ] using ih.mul hg

/-- Cancelling one power of `x` from an analytic identity near zero. -/
private theorem cancel_x {u v : ℝ → ℝ} (hu : AnalyticAt ℝ u 0) (hv : AnalyticAt ℝ v 0)
    (h : ∀ᶠ x in 𝓝 0, x * u x = x * v x) : ∀ᶠ x in 𝓝 0, u x = v x := by
  rw [← AnalyticAt.frequently_eq_iff_eventually_eq hu hv]
  refine (eventually_nhdsWithin_iff.mpr ?_).frequently
  filter_upwards [h] with x hx hx0
  exact mul_left_cancel₀ hx0 hx

private theorem poly_dvd (hq : AnalyticAt ℝ g 0) (h : ∀ᶠ x in 𝓝 0, p.eval x = x ^ e * g x) :
    X^e ∣ p := by
  induction e generalizing p with
  | zero => simp
  | succ e ih =>
    have h0 := h.self_of_nhds
    simp only [ne_eq, Nat.add_eq_zero_iff, one_ne_zero, and_false, not_false_eq_true, zero_pow,
      zero_mul] at h0
    obtain ⟨r, rfl⟩ : X ∣ p := by
      rw [X_dvd_iff, coeff_zero_eq_eval_zero]; exact h0
    rw [pow_succ']
    refine mul_dvd_mul_left X (ih ?_)
    refine cancel_x (poly_analytic r 0) ((analyticAt_id.pow e).mul hq) ?_
    filter_upwards [h] with x hx
    rw [eval_mul, eval_X] at hx
    rw [hx, pow_succ']; ring

private theorem Rep.dvd (hg : Rep e g p) (hh : Rep e g 0) : X^e ∣ p := by
  obtain ⟨u, hu, H⟩ := hg
  obtain ⟨v, hv, K⟩ := hh
  refine poly_dvd (hv.sub hu) ?_
  filter_upwards [H, K] with x h1 h2
  rw [h1, eval_zero, zero_add] at h2
  simp only [Pi.sub_apply]
  linarith

private theorem rep_zero (h : ∀ᶠ x in 𝓝 0, g x = 0) : Rep e g 0 :=
  ⟨fun _ ↦ 0, analyticAt_const, by filter_upwards [h] with x hx; simp [hx]⟩

private theorem Rep.coeff_zero (he : 0 < e) (hg : Rep e g p) : p.coeff 0 = g 0 := by
  obtain ⟨u, _, H⟩ := hg
  have := H.self_of_nhds
  rw [zero_pow he.ne', zero_mul, add_zero] at this
  rw [this, coeff_zero_eq_eval_zero]

end Transfer

section Relations

variable {a : ℝ} {φ : ℝ → ℝ} {M : ℕ} {r : ℕ → ℝ} {W : ℝ → ℝ} {w : ℝ}

/-- The two stationary equations in the reciprocal variable. -/
private theorem stationary_relations (hw : 0 < w) (hW : AnalyticAt ℝ W 0) (hW0 : W 0 = w)
    (hS : ∀ᶠ x in 𝓝 0, scoreC a φ M r (x * W x) (W x) = 0) :
    let f := fun x ↦ a - x * deriv φ x
    let H := fun x ↦ W x / (1 + W x)
    let Y := fun (j : ℕ) x ↦ 1/(1 - j * x * W x)
    let Z := fun (j : ℕ) x ↦ 1/(1 - (j+1) * x * H x)
    (∀ᶠ x in 𝓝 0, 0 < W x ∧ ∀ j ∈ Finset.range M, 1 - j * x * W x ≠ 0 ∧ 1 - (j+1) * x * H x ≠ 0) ∧
    (∀ᶠ x in 𝓝 0, f x = H x * (f (x * H x) + ∑ j ∈ Finset.range M, r j * Z j x)) ∧
    (∀ (e : ℕ) (q : ℝ → ℝ),
      (∀ᶠ x in 𝓝 0, (x * W x) * scoreK φ M r (x * W x) (W x) = x^e * q x) →
      (∀ᶠ x in 𝓝 0, f (x * H x) - f x + ∑ j ∈ Finset.range M, r j * (Z j x - Y j x) =
        x^e * q x) ∧
      ∀ᶠ x in 𝓝 0, f x - W x * ∑ j ∈ Finset.range M, r j * Y j x = x^e * (W x * q x)) := by
  intro f H Y Z
  have hw1 : 1 + W 0 ≠ 0 := by rw [hW0]; positivity
  have hH : AnalyticAt ℝ H 0 := hW.div (analyticAt_const.add hW) hw1
  have hg : ∀ᶠ x in 𝓝 0, 0 < W x ∧
      ∀ j ∈ Finset.range M, 1 - j * x * W x ≠ 0 ∧ 1 - (j+1) * x * H x ≠ 0 := by
    refine (hW.continuousAt.tendsto.eventually_const_lt (by rw [hW0]; exact hw)).and ?_
    rw [Filter.eventually_all_finset]
    intro j _
    have c1 : ContinuousAt (fun x ↦ 1 - (j : ℝ) * x * W x) 0 :=
      continuousAt_const.sub ((continuousAt_const.mul continuousAt_id).mul hW.continuousAt)
    have c2 : ContinuousAt (fun x ↦ 1 - ((j : ℝ)+1) * x * H x) 0 :=
      continuousAt_const.sub ((continuousAt_const.mul continuousAt_id).mul hH.continuousAt)
    exact (c1.eventually_ne (by simp)).and (c2.eventually_ne (by simp))
  have hA : ∀ᶠ x in 𝓝 0, f x = H x * (f (x * H x) + ∑ j ∈ Finset.range M, r j * Z j x) := by
    filter_upwards [hS, hg] with x h1 h2
    obtain ⟨p0, p1⟩ := h2
    have p2 : 0 < 1 + W x := by linarith
    have q1 : x * W x / W x = x := by field_simp
    have q2 : x * W x / (1 + W x) = x * H x := by simp only [H]; ring
    unfold scoreC at h1
    rw [q1, q2] at h1
    have q3 : W x * ∑ j ∈ Finset.range M, r j / (1 + W x - (j+1) * (x * W x)) =
        H x * ∑ j ∈ Finset.range M, r j * Z j x := by
      rw [Finset.mul_sum, Finset.mul_sum]
      refine Finset.sum_congr rfl fun j hj ↦ ?_
      have q4 : 1 + W x - (j+1) * (x * W x) = (1 + W x) * (1 - (j+1) * x * H x) := by
        simp only [H]; field_simp
      have q5 := (p1 j hj).2
      rw [q4]; simp only [Z]
      rw [show H x = W x / (1 + W x) from rfl] at q5 ⊢
      field_simp
    have q6 := congrArg (fun t ↦ W x * t) h1
    simp only [mul_sub, mul_add, mul_zero] at q6
    rw [q3] at q6
    have q7 : W x * (a * (1/W x)) - W x * (a * (1/(1+W x))) = a - a * H x := by
      simp only [H]; field_simp
    have q8 : W x * (deriv φ x * (x * W x / W x^2)) = x * deriv φ x := by field_simp
    have q9 : W x * (deriv φ (x * H x) * (x * W x / (1 + W x)^2)) =
        H x * ((x * H x) * deriv φ (x * H x)) := by
      generalize deriv φ (x * H x) = D
      simp only [H]; field_simp
    rw [q8, q9] at q6
    simp only [f]
    linear_combination q6 - q7
  refine ⟨hg, hA, fun e q hq ↦ ?_⟩
  have hB : ∀ᶠ x in 𝓝 0, f (x * H x) - f x + ∑ j ∈ Finset.range M, r j * (Z j x - Y j x) =
        x^e * q x := by
    filter_upwards [hq, hg] with x h1 h2
    obtain ⟨p0, p1⟩ := h2
    have p2 : 0 < 1 + W x := by linarith
    have q1 : x * W x / W x = x := by field_simp
    have q2 : x * W x / (1 + W x) = x * H x := by simp only [H]; ring
    rw [← h1]
    unfold scoreK
    rw [q1, q2, mul_add, Finset.mul_sum]
    have q3 : ∑ j ∈ Finset.range M, r j * (Z j x - Y j x) = ∑ j ∈ Finset.range M,
        x * W x * (r j * (-j/(1 - j * (x * W x)) + (j+1)/(1 + W x - (j+1) * (x * W x)))) := by
      refine Finset.sum_congr rfl fun j hj ↦ ?_
      have q4 : 1 + W x - (j+1) * (x * W x) = (1 + W x) * (1 - (j+1) * x * H x) := by
        simp only [H]; field_simp
      have q5 := (p1 j hj).2
      have q6 := (p1 j hj).1
      have q7 : 1 - (j : ℝ) * (x * W x) = 1 - j * x * W x := by ring
      have e1 : Y j x = 1 - x * W x * (-j/(1 - j * x * W x)) := by
        simp only [Y]; field_simp; ring
      have e2 : Z j x = 1 + x * W x * ((j+1)/((1 + W x) * (1 - (j+1) * x * H x))) := by
        have : x * W x * ((j+1)/((1 + W x) * (1 - (j+1) * x * H x))) =
            (j+1) * x * H x / (1 - (j+1) * x * H x) := by
          have hh : W x = H x * (1 + W x) := by simp only [H]; field_simp
          generalize H x = η at *
          rw [show x * W x * ((j+1)/((1 + W x) * (1 - (j+1) * x * η))) =
            W x / (1 + W x) * ((j+1) * x / (1 - (j+1) * x * η)) by
              rw [div_mul_div_comm, ← mul_div_assoc]; congr 1; ring]
          rw [show W x / (1 + W x) = η by rw [div_eq_iff p2.ne']; exact hh]
          ring
        rw [this]; simp only [Z]; field_simp; ring
      rw [q4, q7, e1, e2]; ring
    rw [q3]
    have q8 : x * W x * (deriv φ x / W x - deriv φ (x * H x) / (1 + W x)) =
        x * deriv φ x - (x * H x) * deriv φ (x * H x) := by
      generalize deriv φ (x * H x) = D
      simp only [H]; field_simp
    rw [q8]; simp only [f]; ring
  refine ⟨hB, ?_⟩
  filter_upwards [hA, hB, hg] with x h1 h2 h3
  have p2 : 0 < 1 + W x := by linarith [h3.1]
  have hh : H x * (1 + W x) = W x := by simp only [H]; field_simp
  have hs : ∑ j ∈ Finset.range M, r j * (Z j x - Y j x) =
      ∑ j ∈ Finset.range M, r j * Z j x - ∑ j ∈ Finset.range M, r j * Y j x := by
    rw [← Finset.sum_sub_distrib]; exact Finset.sum_congr rfl fun j _ ↦ by ring
  rw [hs] at h2
  generalize ∑ j ∈ Finset.range M, r j * Z j x = SZ at *
  generalize ∑ j ∈ Finset.range M, r j * Y j x = SY at *
  linear_combination (1 + W x) * h1 + W x * h2 + (f (x * H x) + SZ) * hh

end Relations

section Integer

variable {A M : ℕ} {r : ℕ → ℝ}

private noncomputable def dsum (A : ℕ) (b : ℝ) : ℝ := ∑ i ∈ Finset.range A, 1/(b+i)

private noncomputable def rsum (M : ℕ) (r : ℕ → ℝ) (N : ℝ) : ℝ := ∑ j ∈ Finset.range M, r j/(N-j)

private theorem dsum_analytic {b : ℝ} (hb : 0 < b) : AnalyticAt ℝ (dsum A) b := by
  unfold dsum
  refine Finset.analyticAt_fun_sum _ fun i _ ↦ ?_
  exact analyticAt_const.div (analyticAt_id.add analyticAt_const)
    (show b + (i : ℝ) ≠ 0 by positivity)

private theorem dsum_deriv (hA : 0 < A) {b : ℝ} (hb : 0 < b) : deriv (dsum A) b < 0 := by
  have h : HasDerivAt (dsum A) (∑ i ∈ Finset.range A, -(1/(b+i)^2)) b := by
    unfold dsum
    refine HasDerivAt.fun_sum fun i _ ↦ ?_
    have h0 : b + (i : ℝ) ≠ 0 := by positivity
    have := ((hasDerivAt_id' b).add_const (i : ℝ)).fun_inv h0
    simp only [one_div]
    refine this.congr_deriv ?_
    rw [neg_div, one_div]
  rw [h.deriv, Finset.sum_neg_distrib, neg_lt_zero]
  exact Finset.sum_pos (fun i _ ↦ by positivity) ⟨0, Finset.mem_range.mpr hA⟩

private theorem dsum_anti (hA : 0 < A) : StrictAntiOn (dsum A) (Ioi 0) := by
  refine strictAntiOn_of_deriv_neg (convex_Ioi 0)
    (fun b hb ↦ (dsum_analytic hb).continuousAt.continuousWithinAt) fun b hb ↦ ?_
  rw [interior_Ioi] at hb
  exact dsum_deriv hA hb

private theorem dsum_pos (hA : 0 < A) {b : ℝ} (hb : 0 < b) : 0 < dsum A b :=
  Finset.sum_pos (fun i _ ↦ by positivity) ⟨0, Finset.mem_range.mpr hA⟩

private theorem dsum_surj (hA : 0 < A) {y : ℝ} (hy : 0 < y) : ∃ b > 0, dsum A b = y := by
  have h1 : y ≤ dsum A (1/y) := by
    unfold dsum
    have := Finset.single_le_sum (f := fun i : ℕ ↦ 1/(1/y + (i : ℝ)))
      (fun i _ ↦ by positivity) (Finset.mem_range.mpr hA)
    simpa using this
  have h2 : dsum A (A/y) ≤ y := by
    have hA' : (0 : ℝ) < A := Nat.cast_pos.mpr hA
    calc dsum A (A/y) ≤ ∑ i ∈ Finset.range A, 1/(A/y) := by
          refine Finset.sum_le_sum fun i _ ↦ ?_
          have : 0 < (A : ℝ)/y := by positivity
          gcongr
          linarith [Nat.cast_nonneg (α := ℝ) i]
      _ = y := by simp; field_simp
  have hle : 1/y ≤ A/y := by
    have : (1 : ℝ) ≤ A := by exact_mod_cast hA
    gcongr
  have hc : ContinuousOn (dsum A) (Icc (1/y) (A/y)) := fun b hb ↦
    (dsum_analytic ((one_div_pos.mpr hy).trans_le hb.1)).continuousAt.continuousWithinAt
  obtain ⟨b, hb, hbe⟩ := intermediate_value_Icc' hle hc ⟨h2, h1⟩
  exact ⟨b, (one_div_pos.mpr hy).trans_le hb.1, hbe⟩

private theorem sub_index_pos {N : ℝ} (hN : (M : ℝ) - 1 < N) {j : ℕ} (hj : j ∈ Finset.range M) :
    0 < N - j := by
  have : (j : ℝ) + 1 ≤ M := by exact_mod_cast Finset.mem_range.mp hj
  linarith

private theorem rsum_analytic {N : ℝ} (hN : (M : ℝ) - 1 < N) : AnalyticAt ℝ (rsum M r) N := by
  unfold rsum
  refine Finset.analyticAt_fun_sum _ fun j hj ↦ ?_
  exact analyticAt_const.div (analyticAt_id.sub analyticAt_const) (sub_index_pos hN hj).ne'

private theorem rsum_anti (hM : 0 < M) (hr : ∀ j ∈ Finset.range M, 0 < r j) :
    StrictAntiOn (rsum M r) (Ioi ((M : ℝ)-1)) := by
  intro x hx y hy hxy
  refine Finset.sum_lt_sum_of_nonempty ⟨0, Finset.mem_range.mpr hM⟩ fun j hj ↦ ?_
  have h1 := sub_index_pos hx hj
  exact div_lt_div_of_pos_left (hr j hj) h1 (by linarith)

private theorem rsum_pos (hM : 0 < M) (hr : ∀ j ∈ Finset.range M, 0 < r j) {N : ℝ}
    (hN : (M : ℝ) - 1 < N) : 0 < rsum M r N :=
  Finset.sum_pos (fun j hj ↦ div_pos (hr j hj) (sub_index_pos hN hj))
    ⟨0, Finset.mem_range.mpr hM⟩

private theorem rsum_last (hM : 0 < M) (hr : ∀ j ∈ Finset.range M, 0 < r j) {N : ℝ}
    (hN : (M : ℝ) - 1 < N) : r (M-1) / (N - ((M : ℝ)-1)) ≤ rsum M r N := by
  have h := Finset.single_le_sum (f := fun j : ℕ ↦ r j/(N-j))
    (fun j hj ↦ (div_pos (hr j hj) (sub_index_pos hN hj)).le)
    (Finset.mem_range.mpr (Nat.sub_lt hM one_pos))
  simp only [Nat.cast_pred hM] at h
  exact h

/-- The stationary identities cannot hold along an unbounded range at an integer shape. -/
private theorem no_integer_identity (hA : 0 < A) (hM : 0 < M) (hr : ∀ j ∈ Finset.range M, 0 < r j)
    (h : ∀ᶠ b : ℝ in atTop, ∃ N : ℝ, (M : ℝ) - 1 < N ∧ rsum M r N = dsum A b ∧
      dsum A b = dsum A (b + N) + rsum M r (b + N - 1)) : False := by
  have hrM : 0 < r (M-1) := hr _ (Finset.mem_range.mpr (Nat.sub_lt hM one_pos))
  let J := Ioi ((M : ℝ)-1)
  have hex (N : ℝ) : ∃ b, N ∈ J → 0 < b ∧ dsum A b = rsum M r N := by
    by_cases hN : N ∈ J
    · obtain ⟨b, hb, he⟩ := dsum_surj hA (rsum_pos hM hr hN)
      exact ⟨b, fun _ ↦ ⟨hb, he⟩⟩
    · exact ⟨0, fun h ↦ absurd h hN⟩
  choose β hβ using hex
  have hβa {N : ℝ} (hN : N ∈ J) : AnalyticAt ℝ β N := by
    obtain ⟨hb, he⟩ := hβ N hN
    have hD := dsum_analytic (A := A) hb
    have hD0 := (dsum_deriv hA hb).ne
    let g := hD.hasStrictDerivAt.localInverse _ _ _ hD0
    have hg : AnalyticAt ℝ g (dsum A (β N)) := hD.analyticAt_localInverse hD0
    have hg0 : g (dsum A (β N)) = β N := HasStrictFDerivAt.localInverse_apply_image ..
    have hr' : ∀ᶠ y in 𝓝 (dsum A (β N)), dsum A (g y) = y :=
      hD.hasStrictDerivAt.eventually_right_inverse hD0
    rw [he] at hg hg0 hr'
    have hR := rsum_analytic (r := r) hN
    have hc : AnalyticAt ℝ (fun N ↦ g (rsum M r N)) N := AnalyticAt.comp_of_eq hg hR rfl
    refine hc.congr ?_
    have hpos : ∀ᶠ y in 𝓝 N, 0 < g (rsum M r y) :=
      hc.continuousAt.tendsto.eventually_const_lt (by rw [hg0]; exact hb)
    filter_upwards [hpos, hR.continuousAt.eventually hr', isOpen_Ioi.mem_nhds hN] with y h1 h2 h3
    obtain ⟨h4, h5⟩ := hβ y h3
    exact (dsum_anti hA).injOn h1 h4 (h2.trans h5.symm)
  have hβmono : StrictMonoOn β J := by
    intro x hx y hy hxy
    by_contra! hcon
    have h1 := (dsum_anti hA).antitoneOn (hβ y hy).1 (hβ x hx).1 hcon
    rw [(hβ x hx).2, (hβ y hy).2] at h1
    exact (rsum_anti hM hr hx hy hxy).not_ge h1
  let T (N : ℝ) := β N + N
  have hTa {N : ℝ} (hN : N ∈ J) : AnalyticAt ℝ T N := (hβa hN).add analyticAt_id
  have hTmono : StrictMonoOn T J := fun x hx y hy hxy ↦ add_lt_add (hβmono hx hy hxy) hxy
  have hMJ : (M : ℝ) ∈ J := show (M : ℝ) - 1 < M by linarith
  -- the sum of the two parameters reaches the largest count at positive beta
  obtain ⟨N₁, hN₁J, hN₁M, hN₁T⟩ : ∃ N₁ ∈ J, N₁ ≤ M ∧ T N₁ ≤ M := by
    let B := dsum A (1/2)
    have hB : 0 < B := dsum_pos hA (by norm_num)
    obtain ⟨δ, hδ, hδ1, hδ2⟩ : ∃ δ : ℝ, 0 < δ ∧ δ ≤ 1/2 ∧ δ ≤ r (M-1) / B :=
      ⟨min (1/2) (r (M-1) / B), lt_min (by norm_num) (by positivity), min_le_left _ _,
        min_le_right _ _⟩
    have hJ : (M : ℝ) - 1 + δ ∈ J := mem_Ioi.mpr (by linarith)
    refine ⟨(M : ℝ) - 1 + δ, hJ, by linarith, ?_⟩
    have h1 := rsum_last hM hr (N := (M : ℝ) - 1 + δ) (mem_Ioi.mp hJ)
    rw [add_sub_cancel_left] at h1
    have h2 : B ≤ r (M-1) / δ := by
      rw [le_div_iff₀ hδ, mul_comm, ← le_div_iff₀ hB]; exact hδ2
    have h3 : dsum A (1/2) ≤ dsum A (β ((M : ℝ) - 1 + δ)) := by
      rw [(hβ _ hJ).2]; exact h2.trans h1
    have h4 : β ((M : ℝ) - 1 + δ) ≤ 1/2 := by
      by_contra! hcon
      exact ((dsum_anti hA) (mem_Ioi.mpr (show (0 : ℝ) < 1/2 by norm_num))
        (mem_Ioi.mpr (hβ _ hJ).1) hcon).not_ge h3
    simp only [T]; linarith
  have hTM : (M : ℝ) ≤ T M := by have := (hβ _ hMJ).1; simp only [T]; linarith
  have hTc : ContinuousOn T (Icc N₁ M) := fun N hN ↦
    (hTa (show (M : ℝ) - 1 < N from lt_of_lt_of_le hN₁J hN.1)).continuousAt.continuousWithinAt
  obtain ⟨Ns, hNs, hNsT⟩ := intermediate_value_Icc hN₁M hTc ⟨hN₁T, hTM⟩
  have hNsJ : Ns ∈ J := mem_Ioi.mpr (lt_of_lt_of_le (mem_Ioi.mp hN₁J) hNs.1)
  have hsubJ {N : ℝ} (hN : Ns < N) : N ∈ J := mem_Ioi.mpr (lt_trans (mem_Ioi.mp hNsJ) hN)
  have hTgt {N : ℝ} (hN : Ns < N) : (M : ℝ) < T N := by
    rw [← hNsT]; exact hTmono hNsJ (hsubJ hN) hN
  let I (N : ℝ) := rsum M r N - dsum A (T N) - rsum M r (T N - 1)
  have hIa : AnalyticOnNhd ℝ I (Ioi Ns) := by
    intro N hN
    have hN' := hsubJ hN
    have h1 : AnalyticAt ℝ (fun N ↦ dsum A (T N)) N :=
      AnalyticAt.comp_of_eq (g := dsum A) (f := T)
        (dsum_analytic (lt_of_le_of_lt (Nat.cast_nonneg M) (hTgt hN))) (hTa hN') rfl
    have h2 : AnalyticAt ℝ (fun N ↦ rsum M r (T N - 1)) N :=
      AnalyticAt.comp_of_eq (g := rsum M r) (f := fun N ↦ T N - 1)
        (rsum_analytic (by linarith [hTgt hN])) ((hTa hN').sub analyticAt_const) rfl
    exact ((rsum_analytic hN').sub h1).sub h2
  have hrlim : Tendsto (rsum M r) atTop (𝓝 0) := by
    unfold rsum
    rw [show (0 : ℝ) = ∑ j ∈ Finset.range M, (0 : ℝ) by simp]
    refine tendsto_finsetSum _ fun j _ ↦ ?_
    exact Tendsto.div_atTop tendsto_const_nhds (tendsto_atTop_add_const_right _ _ tendsto_id)
  have hI0 : ∀ᶠ N : ℝ in atTop, I N = 0 := by
    obtain ⟨B, hB⟩ := eventually_atTop.mp h
    let B' := max B 1
    have hB'0 : 0 < B' := lt_of_lt_of_le one_pos (le_max_right _ _)
    filter_upwards [hrlim.eventually_lt_const (dsum_pos hA hB'0), eventually_gt_atTop ((M : ℝ)-1)]
      with N h1 hN
    obtain ⟨hb, he⟩ := hβ N hN
    have hbB : B' ≤ β N := by
      by_contra! hcon
      have := (dsum_anti hA) (mem_Ioi.mpr hb) (mem_Ioi.mpr hB'0) hcon
      rw [he] at this; linarith
    obtain ⟨N', hN', h2, h3⟩ := hB (β N) ((le_max_left _ _).trans hbB)
    have : N' = N := (rsum_anti hM hr).injOn hN' hN (h2.trans he)
    subst this
    simp only [I, T]
    rw [h2]; linarith
  have hzero : EqOn I 0 (Ioi Ns) := by
    obtain ⟨B, hB⟩ := eventually_atTop.mp hI0
    let N₀ := max B Ns + 1
    have h1 : N₀ ∈ Ioi Ns := lt_of_le_of_lt (le_max_right B Ns) (lt_add_one _)
    refine hIa.eqOn_zero_of_preconnected_of_eventuallyEq_zero isPreconnected_Ioi h1 ?_
    have h2 : Ioi B ∈ 𝓝 N₀ := isOpen_Ioi.mem_nhds (lt_of_le_of_lt (le_max_left B Ns) (lt_add_one _))
    filter_upwards [h2] with N hN
    exact hB N (le_of_lt hN)
  -- the pole at the largest count
  let Cb := rsum M r Ns
  have hCb : 0 < Cb := rsum_pos hM hr hNsJ
  have hnear : ∀ᶠ N in 𝓝 Ns, T N < M + r (M-1) / (Cb+1) := by
    refine (hTa hNsJ).continuousAt.tendsto.eventually_lt_const ?_
    rw [hNsT]
    have : 0 < r (M-1) / (Cb+1) := by positivity
    linarith
  obtain ⟨N, h1, h2⟩ := ((hnear.filter_mono nhdsWithin_le_nhds).and
    (self_mem_nhdsWithin (a := Ns) (s := Ioi Ns))).exists
  have h3 := hzero h2
  have h4 := hTgt h2
  have h5 : 0 < dsum A (T N) := dsum_pos hA (lt_of_le_of_lt (Nat.cast_nonneg M) h4)
  have h6 := rsum_last hM hr (N := T N - 1) (by linarith)
  have h7 : rsum M r N < Cb := rsum_anti hM hr hNsJ (hsubJ h2) h2
  rw [show T N - 1 - ((M : ℝ) - 1) = T N - M by ring] at h6
  have h8 : Cb + 1 < r (M-1) / (T N - M) := by
    rw [lt_div_iff₀ (by linarith), mul_comm, ← lt_div_iff₀ (by linarith)]
    linarith
  simp only [I, Pi.zero_apply] at h3
  linarith

end Integer

section Flat

open Polynomial in
/-- If the expanded height is stationary to every order, the shape is an integer. -/
private theorem integer_of_flat {a w : ℝ} (ha : 0 < a) (hw : 0 < w) {M : ℕ} {r : ℕ → ℝ}
    (hr : ∀ j, 0 ≤ r j ∧ r j ≤ 1) (hμ : 0 < ∑ j ∈ Finset.range M, r j)
    (hwμ : w * ∑ j ∈ Finset.range M, r j = a) {h : PowerSeries ℝ}
    (h0 : PowerSeries.coeff 0 h = a) (hh : expCoef 1 * h = expCoef a)
    (hc : ∀ d > 0, ∃ W : ℝ → ℝ, AnalyticAt ℝ W 0 ∧ W 0 = w ∧
      (∀ᶠ x in 𝓝 0, scoreC a (corr h d) M r (x * W x) (W x) = 0) ∧
      ∃ q : ℝ → ℝ, AnalyticAt ℝ q 0 ∧
        ∀ᶠ x in 𝓝 0, (x * W x) * scoreK (corr h d) M r (x * W x) (W x) = x ^ d * q x) :
    ∃ A : ℕ, a = A := by
  obtain ⟨ρ, hρ, K, huni⟩ := uniform_coefficients ha hw hr hμ hwμ
  refine integer_of_geometric ha hh (C := K) (R := 1/ρ) fun m ↦ ?_
  let e := m + 1
  have he : 0 < e := Nat.succ_pos m
  obtain ⟨W, hW, hW0, hS, q, hq, hqe⟩ := hc e he
  obtain ⟨hg, -, hBC⟩ := stationary_relations hw hW hW0 hS
  obtain ⟨hB, hC⟩ := hBC e q hqe
  dsimp only at hg hB hC
  let H : ℝ → ℝ := fun x ↦ W x / (1 + W x)
  let Y : ℕ → ℝ → ℝ := fun j x ↦ 1/(1 - j * x * W x)
  let Z : ℕ → ℝ → ℝ := fun j x ↦ 1/(1 - (j+1) * x * H x)
  let co (i : ℕ) : ℝ := (i.factorial : ℝ) * PowerSeries.coeff i h
  let f : ℝ → ℝ := fun x ↦ ∑ i ∈ Finset.range (e+1), co i * x^i
  have hf (x : ℝ) : a - x * deriv (corr h e) x = f x := by
    rw [(corr_deriv h e x).deriv]
    simp only [f, co]
    rw [Finset.sum_range_succ' _ e, mul_neg, sub_neg_eq_add, Finset.mul_sum, add_comm]
    simp only [Nat.factorial_zero, Nat.cast_one, one_mul, pow_zero, mul_one, h0]
    congr 1
    exact Finset.sum_congr rfl fun i _ ↦ by ring
  simp only [hf] at hB hC
  have hw1 : 1 + W 0 ≠ 0 := by rw [hW0]; positivity
  have hH : AnalyticAt ℝ H 0 := hW.div (analyticAt_const.add hW) hw1
  have hYa (j : ℕ) : AnalyticAt ℝ (Y j) 0 :=
    analyticAt_const.div (analyticAt_const.sub ((analyticAt_const.mul analyticAt_id).mul hW))
      (show 1 - (j : ℝ) * 0 * W 0 ≠ 0 by simp)
  have hZa (j : ℕ) : AnalyticAt ℝ (Z j) 0 :=
    analyticAt_const.div (analyticAt_const.sub ((analyticAt_const.mul analyticAt_id).mul hH))
      (show 1 - ((j : ℝ)+1) * 0 * H 0 ≠ 0 by simp)
  obtain ⟨pW, rW⟩ := rep_exists hW e
  obtain ⟨pH, rH⟩ := rep_exists hH e
  choose pY rY using fun j ↦ rep_exists (hYa j) e
  choose pZ rZ using fun j ↦ rep_exists (hZa j) e
  let pf : ℝ[X] := ∑ i ∈ Finset.range (e+1), C (co i) * X^i
  have rf : Rep e f pf := Rep.sum _ fun i _ ↦ (rep_const (co i)).mul (rep_id.pow i)
  have cf {i : ℕ} (hi : i < e+1) : pf.coeff i = co i := by
    simp only [pf, finsetSum_coeff, coeff_C_mul, coeff_X_pow]
    simp [hi]
  have H1 := huni e he pf pW pH pY pZ (by rw [cf (Nat.succ_pos e)]; simp [co, h0])
    (by rw [rW.coeff_zero he, hW0])
    (by
      refine ((rH.mul ((rep_const 1).add rW)).sub rW).dvd (rep_zero ?_)
      filter_upwards [hg] with x hx
      have : 0 < 1 + W x := by linarith [hx.1]
      simp only [H]; field_simp; ring)
    (fun j hj ↦ by
      refine (((rY j).mul ((rep_const 1).sub (((rep_const (j : ℝ)).mul rep_id).mul rW))).sub
        (rep_const 1)).dvd (rep_zero ?_)
      filter_upwards [hg] with x hx
      have := (hx.2 j hj).1
      simp only [Y]; field_simp; ring)
    (fun j hj ↦ by
      refine (((rZ j).mul ((rep_const 1).sub (((rep_const ((j : ℝ)+1)).mul rep_id).mul rH))).sub
        (rep_const 1)).dvd (rep_zero ?_)
      filter_upwards [hg] with x hx
      have := (hx.2 j hj).2
      change 1 - ((j : ℝ)+1) * x * H x ≠ 0 at this
      simp only [Z]; field_simp; ring)
    (by
      refine (rf.sub (rW.mul (Rep.sum _ fun j _ ↦ (rep_const (r j)).mul (rY j)))).dvd ?_
      exact ⟨fun x ↦ W x * q x, hW.mul hq, by
        filter_upwards [hC] with x hx; rw [eval_zero, zero_add]; exact hx⟩)
    (by
      have rcomp : Rep e (fun x ↦ f (x * H x))
          (∑ i ∈ Finset.range (e+1), C (co i) * (X * pH)^i) :=
        Rep.sum _ fun i _ ↦ (rep_const (co i)).mul ((rep_id.mul rH).pow i)
      have D := ((rcomp.sub rf).add (Rep.sum (Finset.range M) fun j _ ↦
        (rep_const (r j)).mul ((rZ j).sub (rY j)))).dvd
          ⟨q, hq, by filter_upwards [hB] with x hx; rw [eval_zero, zero_add]; exact hx⟩
      have D2 : X^e ∣ C (co e) * (X * pH)^e := by
        rw [mul_pow]; exact ⟨C (co e) * pH^e, by ring⟩
      have D3 := dvd_sub D D2
      convert! D3 using 1
      rw [Finset.sum_range_succ _ e]
      have : ∑ i ∈ Finset.range e, C (pf.coeff i) * (X * pH)^i =
          ∑ i ∈ Finset.range e, C (co i) * (X * pH)^i :=
        Finset.sum_congr rfl fun i hi ↦ by
          rw [cf (Nat.lt_succ_of_lt (Finset.mem_range.mp hi))]
      rw [this]; ring)
    m (Nat.lt_succ_self m)
  rw [cf (by omega : m < e+1)] at H1
  rw [one_div, inv_pow, ← div_eq_mul_inv, le_div_iff₀ (by positivity)]
  exact H1

/-- A function divisible by every power of `x` vanishes near zero. -/
private theorem eventually_zero_of_flat {g : ℝ → ℝ}
    (h : ∀ e : ℕ, ∃ q : ℝ → ℝ, AnalyticAt ℝ q 0 ∧ ∀ᶠ x in 𝓝 0, g x = x^e * q x) :
    ∀ᶠ x in 𝓝 0, g x = 0 := by
  have hg : AnalyticAt ℝ g 0 := by
    obtain ⟨q, hq, hqe⟩ := h 0
    exact hq.congr (by filter_upwards [hqe] with x hx; simp [hx])
  by_contra h0
  obtain ⟨m, u, hu, hu0, hgu⟩ := hg.exists_eventuallyEq_pow_smul_ne_zero_iff.mpr h0
  simp only [sub_zero, smul_eq_mul] at hgu
  obtain ⟨q, hq, hqe⟩ := h (m+1)
  have hlim : ∀ᶠ x in 𝓝[≠] (0 : ℝ), u x = x * q x := by
    refine eventually_nhdsWithin_iff.mpr ?_
    filter_upwards [hgu, hqe] with x h1 h2 hx
    rw [h1, pow_succ, mul_assoc] at h2
    exact mul_left_cancel₀ (pow_ne_zero m hx) h2
  have h2 :=
    (AnalyticAt.frequently_eq_iff_eventually_eq hu (analyticAt_id.mul hq)).mp hlim.frequently
  exact hu0 (by simpa using h2.self_of_nhds)

/-- The exact correction at an integer shape. -/
private noncomputable def intCorr (A : ℕ) (x : ℝ) : ℝ := ∑ i ∈ Finset.range A, log (1 + i*x)

private theorem intCorr_analytic (A : ℕ) : AnalyticAt ℝ (intCorr A) 0 := by
  unfold intCorr
  refine Finset.analyticAt_fun_sum _ fun i _ ↦ ?_
  have : AnalyticAt ℝ (fun x : ℝ ↦ 1 + (i : ℝ)*x) 0 :=
    analyticAt_const.add (analyticAt_const.mul analyticAt_id)
  exact AnalyticAt.comp_of_eq (analyticAt_log one_pos) this (by simp)

private theorem intCorr_deriv (A : ℕ) {x : ℝ} (hx : 0 ≤ x) :
    A - x * deriv (intCorr A) x = ∑ i ∈ Finset.range A, 1/(1 + i*x) := by
  have h : HasDerivAt (intCorr A) (∑ i ∈ Finset.range A, i/(1 + i*x)) x := by
    unfold intCorr
    refine HasDerivAt.fun_sum fun i _ ↦ ?_
    have := ((hasDerivAt_id' x).const_mul (i : ℝ)).const_add 1
    simpa using this.log (by positivity)
  rw [h.deriv, Finset.mul_sum, sub_eq_iff_eq_add, ← Finset.sum_add_distrib]
  have : ∀ i ∈ Finset.range A, 1/(1 + (i : ℝ)*x) + x*(i/(1 + i*x)) = 1 := fun i _ ↦ by
    have : 0 < 1 + (i : ℝ)*x := by positivity
    field_simp
  rw [Finset.sum_congr rfl this]; simp

private theorem integer_not_flat {A : ℕ} (hA : 0 < A) {w : ℝ} (hw : 0 < w) {M : ℕ} (hM : 0 < M)
    {r : ℕ → ℝ} (hr : ∀ j ∈ Finset.range M, 0 < r j) {W : ℝ → ℝ} (hW : AnalyticAt ℝ W 0)
    (hW0 : W 0 = w) (hS : ∀ᶠ x in 𝓝 0, scoreC A (intCorr A) M r (x * W x) (W x) = 0)
    (hflat : ∀ e : ℕ, ∃ q : ℝ → ℝ, AnalyticAt ℝ q 0 ∧
      ∀ᶠ x in 𝓝 0, (x * W x) * scoreK (intCorr A) M r (x * W x) (W x) = x^e * q x) : False := by
  obtain ⟨hg, hAA, hBC⟩ := stationary_relations hw hW hW0 hS
  have hC := eventually_zero_of_flat fun e ↦ by
    obtain ⟨q, hq, hqe⟩ := hflat e
    exact ⟨fun x ↦ W x * q x, hW.mul hq, (hBC e q hqe).2⟩
  dsimp only at hg hAA hC
  refine no_integer_identity hA hM hr ?_
  have ht : Tendsto (fun b : ℝ ↦ 1/b) atTop (𝓝 0) := by
    simpa [one_div] using tendsto_inv_atTop_zero (𝕜 := ℝ)
  have hsmall : ∀ᶠ x in 𝓝 0, x * W x * M < 1 := by
    have : ContinuousAt (fun x ↦ x * W x * M) 0 :=
      (continuousAt_id.mul hW.continuousAt).mul continuousAt_const
    exact this.tendsto.eventually_lt_const (by simp)
  filter_upwards [ht.eventually hg, ht.eventually hAA, ht.eventually hC, ht.eventually hsmall,
    eventually_gt_atTop 0] with b h1 h2 h3 h4 hb
  let x := 1/b
  have hx : 0 < x := one_div_pos.mpr hb
  change (0 < W x ∧ ∀ j ∈ Finset.range M, 1 - j * x * W x ≠ 0 ∧
    1 - (j+1) * x * (W x / (1 + W x)) ≠ 0) at h1
  change A - x * deriv (intCorr A) x = W x / (1 + W x) *
    (A - x * (W x / (1 + W x)) * deriv (intCorr A) (x * (W x / (1 + W x))) +
      ∑ j ∈ Finset.range M, r j * (1/(1 - (j+1) * x * (W x / (1 + W x))))) at h2
  change A - x * deriv (intCorr A) x -
    W x * ∑ j ∈ Finset.range M, r j * (1/(1 - j * x * W x)) = 0 at h3
  change x * W x * M < 1 at h4
  obtain ⟨p0, p1⟩ := h1
  have hbx : b = 1/x := by simp [x]
  generalize hwx : W x = v at *
  have hη : 0 < v/(1+v) := by positivity
  rw [intCorr_deriv A hx.le] at h2 h3
  rw [intCorr_deriv A (by positivity)] at h2
  have hxv : 0 < x * v := by positivity
  have d1 : dsum A b = x * ∑ i ∈ Finset.range A, 1/(1 + i*x) := by
    unfold dsum
    rw [Finset.mul_sum]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [hbx]; field_simp
  have hT : b + 1/(x*v) = 1/(x * (v/(1+v))) := by rw [hbx]; field_simp; ring
  have d2 : dsum A (b + 1/(x*v)) = x * (v/(1+v)) *
      ∑ i ∈ Finset.range A, 1/(1 + i*(x * (v/(1+v)))) := by
    unfold dsum
    rw [Finset.mul_sum, hT]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    have : 0 < x * (v/(1+v)) := by positivity
    generalize x * (v/(1+v)) = y at *
    field_simp
  refine ⟨1/(x*v), ?_, ?_, ?_⟩
  · have : (M : ℝ) < 1/(x*v) := by rw [lt_div_iff₀ hxv]; linarith
    linarith
  · have e1 : rsum M r (1/(x*v)) =
        x * (v * ∑ j ∈ Finset.range M, r j * (1/(1 - j * x * v))) := by
      unfold rsum
      rw [Finset.mul_sum, Finset.mul_sum]
      refine Finset.sum_congr rfl fun j hj ↦ ?_
      have q1 := (p1 j hj).1
      have q2 : 1/(x*v) - j = (1 - j * x * v)/(x*v) := by field_simp
      rw [q2]; field_simp
    rw [e1, d1]
    congr 1; linarith
  · have e2 : rsum M r (b + 1/(x*v) - 1) = x * (v/(1+v)) *
        ∑ j ∈ Finset.range M, r j * (1/(1 - (j+1) * x * (v/(1+v)))) := by
      unfold rsum
      rw [Finset.mul_sum, hT]
      refine Finset.sum_congr rfl fun j hj ↦ ?_
      have q1 := (p1 j hj).2
      have q3 : 0 < x * (v/(1+v)) := by positivity
      rw [mul_assoc ((j : ℝ)+1)] at q1 ⊢
      generalize x * (v/(1+v)) = y at *
      have q2 : 1/y - 1 - j = (1 - (j+1) * y)/y := by field_simp; ring
      rw [q2]; field_simp
    rw [d1, d2, e2, h2]; ring

end Flat

section Ties

/-- Mean log likelihood without the count constants. -/
private noncomputable def meanHeight (a : ℝ) (M : ℕ) (r : ℕ → ℝ) (N : ℕ) (b : ℝ) : ℝ :=
  -∑ j ∈ Finset.range N, log (1+a/(b+j)) +
    ∑ j ∈ Finset.range M, r j * (log ((N : ℝ)-j) - log (b+N-(j+1)))

/-- Replacing the zero-count factor by its expansion gives the expanded height. -/
private theorem meanHeight_sub {a : ℝ} {φ : ℝ → ℝ} {M : ℕ} {r : ℕ → ℝ} {N : ℕ} (hN : 0 < N)
    (hMN : M ≤ N) {c : ℝ} (hc : 0 < c) :
    meanHeight a M r N (c*N) - height a φ M r (1/N) c =
      -∑ j ∈ Finset.range N, log (1+a/(c*N+j)) -
        (a * log (c*N) + φ (1/(c*N)) - (a * log (c*N+N) + φ (1/(c*N+N)))) := by
  have hN' : (0 : ℝ) < N := Nat.cast_pos.mpr hN
  have h1 : (1/(N : ℝ))/c = 1/(c*N) := by field_simp
  have h2 : (1/(N : ℝ))/(1+c) = 1/(c*N+N) := by field_simp; ring
  have h3 : log (c*N) - log (c*N+N) = log c - log (1+c) := by
    rw [show c*N+N = (1+c)*N by ring, log_mul hc.ne' hN'.ne', log_mul (by positivity) hN'.ne']
    ring
  have h4 : ∑ j ∈ Finset.range M, r j * (log ((N : ℝ)-j) - log (c*N+N-(j+1))) =
      ∑ j ∈ Finset.range M, r j * (log (1-j*(1/(N : ℝ))) - log (1+c-(j+1)*(1/(N : ℝ)))) := by
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    have hj' : (j : ℝ) + 1 ≤ N := by
      exact_mod_cast (Nat.succ_le_of_lt (Finset.mem_range.mp hj)).trans hMN
    have e1 : (N : ℝ) - j = N * (1-j*(1/(N : ℝ))) := by field_simp
    have e2 : c*N+N-((j : ℝ)+1) = N * (1+c-(j+1)*(1/(N : ℝ))) := by field_simp; ring
    have hcN : 0 < c * N := by positivity
    have p1 : 0 < 1-j*(1/(N : ℝ)) := by
      have : 0 < (N : ℝ) * (1-j*(1/(N : ℝ))) := by rw [← e1]; linarith
      exact (mul_pos_iff_of_pos_left hN').mp this
    have p2 : 0 < 1+c-(j+1)*(1/(N : ℝ)) := by
      have : 0 < (N : ℝ) * (1+c-(j+1)*(1/(N : ℝ))) := by rw [← e2]; linarith
      exact (mul_pos_iff_of_pos_left hN').mp this
    rw [e1, e2, log_mul hN'.ne' p1.ne', log_mul hN'.ne' p2.ne']
    ring
  unfold meanHeight height
  rw [h1, h2, h4]
  linear_combination a * h3

private theorem intCorr_telescope {A : ℕ} (N : ℕ) {b : ℝ} (hb : 0 < b) :
    -∑ j ∈ Finset.range N, log (1+(A : ℝ)/(b+j)) =
      A * log b + intCorr A (1/b) - (A * log (b+N) + intCorr A (1/(b+N))) := by
  let G (s : ℝ) := ∑ i ∈ Finset.range A, log (s+i)
  have hG {s : ℝ} (hs : 0 < s) : A * log s + intCorr A (1/s) = G s := by
    have : ∀ i ∈ Finset.range A, log (s+i) = log s + log (1+i*(1/s)) := fun i _ ↦ by
      rw [← log_mul hs.ne' (by positivity)]; congr 1; field_simp
    simp only [G]
    rw [Finset.sum_congr rfl this, Finset.sum_add_distrib]
    simp [intCorr]
  have hstep {s : ℝ} (hs : 0 < s) : G (s+1) - G s = log (1+(A : ℝ)/s) := by
    have h1 := Finset.sum_range_sub (fun i : ℕ ↦ log (s+i)) A
    simp only [Nat.cast_zero, add_zero] at h1
    have h2 : G (s+1) - G s = ∑ i ∈ Finset.range A, (log (s+(i+1 : ℕ)) - log (s+i)) := by
      simp only [G]; rw [← Finset.sum_sub_distrib]
      refine Finset.sum_congr rfl fun i _ ↦ ?_
      push_cast; congr 2; ring
    rw [h2, h1, ← log_div (by positivity) hs.ne']
    congr 1; field_simp
  rw [hG hb, hG (by positivity)]
  have h1 := Finset.sum_range_sub (fun j : ℕ ↦ G (b+j)) N
  simp only [Nat.cast_zero, add_zero] at h1
  have h2 : ∑ j ∈ Finset.range N, log (1+(A : ℝ)/(b+j)) =
      ∑ j ∈ Finset.range N, (G (b+(j+1 : ℕ)) - G (b+j)) := by
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    rw [← hstep (by positivity)]
    push_cast; rw [add_assoc]
  rw [h2, h1]; ring

/-- Infinitely many optimized heights cannot equal the supremum of all large sizes. -/
private theorem no_infinite_ties {a w : ℝ} (ha : 0 < a) (hw : 0 < w) {M : ℕ} (hM : 0 < M)
    {r : ℕ → ℝ} (hr : ∀ j, 0 ≤ r j ∧ r j ≤ 1) (hr' : ∀ j ∈ Finset.range M, 0 < r j)
    (hwμ : w * ∑ j ∈ Finset.range M, r j = a) {N : ℕ → ℕ} {b : ℕ → ℝ} {F : ℝ}
    (hN : Tendsto N atTop atTop) (hb : Tendsto (fun i ↦ b i / N i) atTop (𝓝 w))
    (hle : ∀ i, ∀ t > 0, meanHeight a M r (N i) t ≤ F)
    (heq : ∀ i, meanHeight a M r (N i) (b i) = F) : False := by
  have hμ : 0 < ∑ j ∈ Finset.range M, r j := Finset.sum_pos hr' ⟨0, Finset.mem_range.mpr hM⟩
  obtain ⟨h, h0, hh⟩ := exists_shift_series a
  have hnear {c : ℝ} (hc : |c-w| ≤ w/2) : w/2 ≤ c := by
    have := (abs_le.mp hc).1; linarith
  obtain ⟨A, rfl⟩ := integer_of_flat ha hw hr hμ hwμ h0 hh fun d hd ↦ by
    have hφ : AnalyticAt ℝ (corr h d) 0 := by
      unfold corr
      exact (Finset.analyticAt_fun_sum _ fun m _ ↦
        analyticAt_const.mul (analyticAt_id.pow _)).neg
    obtain ⟨W, hW, hW0, hS, hflat⟩ := critical_curve hw hφ hμ hwμ hN hb hle heq
    refine ⟨W, hW, hW0, hS, hflat d ?_⟩
    obtain ⟨C, hC, hB⟩ := zero_factor_bound ha h0 hh d
    refine ⟨C * (2/w)^(d+1), w/2, by positivity, ?_⟩
    filter_upwards [eventually_ge_atTop M, eventually_gt_atTop 0] with n hn hn0 c hc
    have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn0
    have hcw := hnear hc
    have hc0 : 0 < c := by linarith
    rw [meanHeight_sub hn0 hn hc0]
    refine (hB n (c*n) (by positivity)).trans ?_
    have e1 : (n : ℝ) * (C/(c*n)^(d+1)) = C * (1/c)^(d+1) * (1/n)^d := by
      rw [mul_pow, pow_succ (n : ℝ), div_pow, div_pow, one_pow, one_pow]
      field_simp
    rw [e1]
    have e2 : 1/c ≤ 2/w := by
      rw [div_le_div_iff₀ hc0 hw]; linarith
    gcongr
  have hA : 0 < A := Nat.cast_pos.mp ha
  obtain ⟨W, hW, hW0, hS, hflat⟩ := critical_curve hw (intCorr_analytic A) hμ hwμ hN hb hle heq
  refine integer_not_flat hA hw hM hr' hW hW0 hS fun e ↦ hflat e ⟨0, w/2, by positivity, ?_⟩
  filter_upwards [eventually_ge_atTop M, eventually_gt_atTop 0] with n hn hn0 c hc
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn0
  have hc0 : 0 < c := by linarith [hnear hc]
  rw [meanHeight_sub hn0 hn hc0, intCorr_telescope n (by positivity), sub_self]
  simp

end Ties

section Likelihood

open BetaBinomial

variable {n : ℕ}

/-- Fraction of the sample above `j`. -/
private noncomputable def tailFrac (x : Fin n → ℕ) (j : ℕ) : ℝ :=
  ((Finset.univ.filter fun i ↦ j < x i).card : ℝ) / n

private theorem tailFrac_sum (hn : 0 < n) (x : Fin n → ℕ) {M : ℕ} (hM : ∀ i, x i ≤ M) (g : ℕ → ℝ) :
    (n : ℝ) * ∑ j ∈ Finset.range M, tailFrac x j * g j = ∑ i, ∑ j ∈ Finset.range (x i), g j := by
  have hn' : (n : ℝ) ≠ 0 := by positivity
  have h1 (i : Fin n) : ∑ j ∈ Finset.range (x i), g j =
      ∑ j ∈ Finset.range M, if j < x i then g j else 0 := by
    rw [← Finset.sum_filter]
    refine Finset.sum_congr ?_ fun _ _ ↦ rfl
    ext j; simp only [Finset.mem_range, Finset.mem_filter]
    have := hM i; omega
  simp only [h1]
  rw [Finset.sum_comm, Finset.mul_sum]
  refine Finset.sum_congr rfl fun j _ ↦ ?_
  rw [← Finset.sum_filter, Finset.sum_const, nsmul_eq_mul]
  unfold tailFrac; field_simp

/-- Count constants of the sample at held shape. -/
private noncomputable def countConst (x : Fin n → ℕ) (a : ℝ) : ℝ :=
  ∑ i, ((∑ j ∈ Finset.range (x i), log (a+j)) - log ((x i).factorial : ℝ))

private theorem logLik_meanHeight (hn : 0 < n) (x : Fin n → ℕ) {M : ℕ} (hM : ∀ i, x i ≤ M)
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) {N : ℕ} (hN : ∀ i, x i ≤ N) :
    logLik N x a b = n * meanHeight a M (tailFrac x) N b + countConst x a := by
  unfold meanHeight
  rw [mul_add, tailFrac_sum hn x hM]
  have hz : -∑ j ∈ Finset.range N, log (1+a/(b+j)) = risingLog N b - risingLog N (a+b) := by
    unfold risingLog
    rw [← Finset.sum_sub_distrib, ← Finset.sum_neg_distrib]
    refine Finset.sum_congr rfl fun j _ ↦ ?_
    have : 0 < b + (j : ℝ) := by positivity
    rw [← log_div this.ne' (by positivity), ← log_inv]
    congr 1; field_simp; ring
  rw [hz]
  have hterm (i : Fin n) : log (N.choose (x i)) + risingLog (x i) a + risingLog (N - x i) b -
      risingLog N (a+b) = (risingLog N b - risingLog N (a+b)) +
        (∑ j ∈ Finset.range (x i), (log ((N : ℝ)-j) - log (b+N-(j+1)))) +
        ((∑ j ∈ Finset.range (x i), log (a+j)) - log ((x i).factorial : ℝ)) := by
    have hk := hN i
    have h1 : log (N.choose (x i) : ℝ) =
        ∑ j ∈ Finset.range (x i), log ((N : ℝ)-j) - log ((x i).factorial : ℝ) := by
      have h := congrArg (fun N : ℕ ↦ (N : ℝ)) (Nat.descFactorial_eq_factorial_mul_choose N (x i))
      simp only [Nat.descFactorial_eq_prod_range, Nat.cast_mul, Nat.cast_prod] at h
      have h' : ∏ j ∈ Finset.range (x i), ((N - j : ℕ) : ℝ) =
          ∏ j ∈ Finset.range (x i), ((N : ℝ)-j) :=
        Finset.prod_congr rfl fun j hj ↦ Nat.cast_sub ((Finset.mem_range.mp hj).le.trans hk)
      rw [h'] at h
      have hpos : ∀ j ∈ Finset.range (x i), (N : ℝ)-j ≠ 0 := fun j hj ↦ by
        have : (j : ℝ) < N := by exact_mod_cast (Finset.mem_range.mp hj).trans_le hk
        linarith
      have hf : ((x i).factorial : ℝ) ≠ 0 := by positivity
      have hc : (N.choose (x i) : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.choose_pos hk).ne'
      rw [← log_prod hpos, h, log_mul hf hc]; ring
    have h2 : risingLog N b = risingLog (N - x i) b +
        ∑ j ∈ Finset.range (x i), log (b+N-(j+1)) := by
      unfold risingLog
      conv_lhs => rw [← Nat.sub_add_cancel hk, Finset.sum_range_add]
      congr 1
      rw [← Finset.sum_range_reflect]
      refine Finset.sum_congr rfl fun j hj ↦ ?_
      have hj' := Finset.mem_range.mp hj
      congr 1
      have : (N - x i + (x i - 1 - j) : ℕ) + (j + 1) = N := by omega
      have := congrArg (fun N : ℕ ↦ (N : ℝ)) this
      push_cast at this ⊢
      linarith
    rw [h1, h2, Finset.sum_sub_distrib]
    unfold risingLog
    ring
  unfold logLik countConst
  rw [Finset.sum_congr rfl fun i _ ↦ hterm i, Finset.sum_add_distrib, Finset.sum_add_distrib]
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]

/-- At held shape, no growing sequence of sizes has optimized height equal to the
negative-binomial boundary value, unless some finite fit is strictly better. -/
private theorem finitely_many_ties (hn : 0 < n) (x : Fin n → ℕ) (hnc : ∀ c, ¬ ∀ i, x i = c)
    {a : ℝ} (ha : 0 < a)
    (hle : ∀ N, (∀ i, x i ≤ N) → ∀ b > 0, logLik N x a b ≤ NegBinomial.profile x a) :
    ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) → ∀ b > 0, logLik N x a b < NegBinomial.profile x a := by
  by_contra! hcon
  choose N hNK hNx b hb hbL using hcon
  have heq (K : ℕ) : logLik (N K) x a (b K) = NegBinomial.profile x a :=
    le_antisymm (hle _ (hNx K) _ (hb K)) (hbL K)
  have hNt : Tendsto N atTop atTop := tendsto_atTop_mono (fun j ↦ (hNK j).le) tendsto_id
  have hx : ∃ i, 0 < x i := by
    obtain ⟨i, hi⟩ := not_forall.mp (hnc 0)
    exact ⟨i, Nat.pos_of_ne_zero hi⟩
  have hmean : 0 < NegBinomial.mean x := (NegBinomial.mean_pos_iff hn x).mpr hx
  have hlim := (Base8bBBinom.held_alpha_nonconstant_maximizing_escape hn x hnc ha hNx hb
    (fun K δ A _ ↦ by
      filter_upwards [hNt.eventually_gt_atTop K] with j hj h
      exact absurd h.1 (not_le.mpr hj))
    (H := exp (NegBinomial.profile x a))
    (fun m hm c hc ↦ exp_le_exp.mpr (hle m hm c hc))
    (by simp only [heq]; exact tendsto_const_nhds)).2.2
  let M := Finset.univ.sup x
  have hM (i : Fin n) : x i ≤ M := Finset.le_sup (f := x) (Finset.mem_univ i)
  have hM0 : 0 < M := by obtain ⟨i, hi⟩ := hx; exact hi.trans_le (hM i)
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have hsum : ∑ j ∈ Finset.range M, tailFrac x j = NegBinomial.mean x := by
    have := tailFrac_sum hn x hM (fun _ ↦ 1)
    simp only [mul_one, Finset.sum_const, Finset.card_range, nsmul_eq_mul] at this
    unfold NegBinomial.mean NegBinomial.total
    rw [← this]; field_simp
  let w := a / NegBinomial.mean x
  have hw : 0 < w := by positivity
  have hblim : Tendsto (fun i ↦ b i / N i) atTop (𝓝 w) := by
    have hp : NegBinomial.prob x a ≠ 1 := by
      unfold NegBinomial.prob
      rw [ne_eq, div_eq_one_iff_eq (by positivity)]; linarith
    have h1 := hlim.div (tendsto_const_nhds.sub hlim) (sub_ne_zero.mpr hp.symm)
    have h2 : NegBinomial.prob x a / (1 - NegBinomial.prob x a) = w := by
      unfold NegBinomial.prob
      have h3 : 0 < a + NegBinomial.mean x := by positivity
      have h4 : 1 - a / (a + NegBinomial.mean x) =
          NegBinomial.mean x / (a + NegBinomial.mean x) := by
        field_simp; ring
      rw [h4, div_div_div_cancel_right₀ h3.ne']
    rw [h2] at h1
    refine h1.congr' ?_
    filter_upwards [hNt.eventually_gt_atTop 0] with j hj
    have hj' : (0 : ℝ) < N j := Nat.cast_pos.mpr hj
    have := hb j
    simp only [Pi.div_apply]
    have h3 : 1 - b j / (b j + N j) = N j / (b j + N j) := by field_simp; ring
    rw [h3]; field_simp
  refine no_infinite_ties (r := tailFrac x) (N := N) (b := b)
    (F := (NegBinomial.profile x a - countConst x a)/n) ha hw hM0 (fun j ↦ ⟨?_, ?_⟩) (fun j hj ↦ ?_)
    ?_ hNt hblim (fun i t ht ↦ ?_) fun i ↦ ?_
  · unfold tailFrac; positivity
  · unfold tailFrac
    rw [div_le_one hn']
    exact_mod_cast (Finset.card_filter_le _ _).trans (by simp)
  · unfold tailFrac
    refine div_pos (Nat.cast_pos.mpr (Finset.card_pos.mpr ?_)) hn'
    obtain ⟨i, _, hi⟩ := Finset.exists_mem_eq_sup Finset.univ ⟨⟨0, hn⟩, Finset.mem_univ _⟩ x
    exact ⟨i, Finset.mem_filter.mpr ⟨Finset.mem_univ i, by rw [← hi]; exact Finset.mem_range.mp hj⟩⟩
  · rw [hsum]; exact div_mul_cancel₀ _ hmean.ne'
  · have := hle _ (hNx i) t ht
    rw [logLik_meanHeight hn x hM ha ht (hNx i)] at this
    rw [le_div_iff₀ hn']; linarith
  · have := heq i
    rw [logLik_meanHeight hn x hM ha (hb i) (hNx i)] at this
    rw [eq_div_iff hn'.ne']; linarith

end Likelihood

section Main

open BetaBinomial

variable {n : ℕ}

/-- With alpha held at any positive real and nonconstant counts, either some finite fit
strictly beats the negative-binomial boundary value, or every sufficiently large size falls
strictly below it. In particular only finitely many sizes can tie with the boundary. -/
theorem strict_witness_or_strict_tail (hn : 0 < n) (x : Fin n → ℕ) (hnc : ∀ c, ¬ ∀ i, x i = c)
    {a : ℝ} (ha : 0 < a) :
    (∃ N, (∀ i, x i ≤ N) ∧ ∃ b > 0, NegBinomial.profile x a < logLik N x a b) ∨
      ∃ K : ℕ, ∀ N > K, (∀ i, x i ≤ N) → ∀ b > 0, logLik N x a b < NegBinomial.profile x a := by
  by_cases h : ∃ N, (∀ i, x i ≤ N) ∧ ∃ b > 0, NegBinomial.profile x a < logLik N x a b
  · exact Or.inl h
  · push Not at h
    exact Or.inr (finitely_many_ties hn x hnc ha h)

/-- Held-alpha classification for every nonempty count sample and every real `a > 0`.
All zeros are fitted exactly by size zero, positive constants have no maximum, and
nonconstant samples have a cutoff `K` and one conditional optimum `b m` per compatible size
such that the global maximizers are exactly the pairs `(m, b m)`, `m ≤ K`, whose height is
greatest among the compatible sizes up to `K` and at least the boundary value. Beyond `K`
every fit is strictly worse than the boundary value or than some listed fit. -/
theorem held_alpha_classification (hn : 0 < n) (x : Fin n → ℕ) {a : ℝ} (ha : 0 < a) :
    let D : Set (ℕ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ 0 < q.2}
    let L := fun q : ℕ × ℝ ↦ logLik q.1 x a q.2
    ((∀ i, x i = 0) → ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    ((∃ c > 0, ∀ i, x i = c) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∀ c, ¬ ∀ i, x i = c) →
      ∃ K : ℕ, ∃ b : ℕ → ℝ,
        (∀ m, (∀ i, x i ≤ m) → b m ∈ Ioi 0 ∧
          ∀ c ∈ Ioi 0, IsMaxOn (logLik m x a) (Ioi 0) c ↔ c = b m) ∧
        (∀ q ∈ D, K < q.1 → L q < NegBinomial.profile x a ∨
          ∃ m ≤ K, (∀ i, x i ≤ m) ∧ L q < L (m, b m)) ∧
        ∀ q ∈ D, IsMaxOn L D q ↔ q.1 ≤ K ∧ q.2 = b q.1 ∧ NegBinomial.profile x a ≤ L q ∧
          ∀ m ≤ K, (∀ i, x i ≤ m) → L (m, b m) ≤ L q) := by
  classical
  intro D L
  have E := D7BBinom.held_alpha_elementary_maximizers hn x ha
  refine ⟨E.1, fun ⟨c, hc, hx⟩ ↦ E.2.1 c hc hx, fun hnc ↦ ?_⟩
  have hs := (Base8bBBinom.held_alpha_criterion hn x ha).2 hnc
  let b (m : ℕ) : ℝ := if h : ∀ i, x i ≤ m then (hs m h).exists.choose else 1
  have hb {m : ℕ} (hm : ∀ i, x i ≤ m) :
      0 < b m ∧ IsMaxOn (logLik m x a) (Ioi 0) (b m) := by
    simpa only [b, dite_eq_left hm, mem_Ioi] using (hs m hm).exists.choose_spec
  have uniq {m : ℕ} (hm : ∀ i, x i ≤ m) {q : ℝ} (hq : 0 < q) :
      IsMaxOn (logLik m x a) (Ioi 0) q ↔ q = b m := by
    refine ⟨fun h ↦ (hs m hm).unique ⟨hq, h⟩ (hb hm), fun e ↦ ?_⟩
    rw [e]
    exact (hb hm).2
  obtain ⟨K, hK⟩ : ∃ K : ℕ, ∀ q ∈ D, K < q.1 → L q < NegBinomial.profile x a ∨
      ∃ m ≤ K, (∀ i, x i ≤ m) ∧ L q < L (m, b m) := by
    rcases strict_witness_or_strict_tail hn x hnc ha with ⟨N, hN, t, ht, hw⟩ | ⟨K, hK⟩
    · obtain ⟨K, _, H⟩ := D8BBinomAlpha.strict_witness_prefix hn x ha hnc (N, t) ⟨hN, ht⟩ hw
      refine ⟨K, fun q hq hKq ↦ Or.inr ⟨N, H.2.1.1, hN, ?_⟩⟩
      exact (H.2.2.2.2.1 q hq hKq).trans_le ((hb hN).2 ht)
    · exact ⟨K, fun q hq hKq ↦ Or.inl (hK _ hKq hq.1 _ hq.2)⟩
  refine ⟨K, b, fun m hm ↦ ⟨(hb hm).1, fun c hc ↦ uniq hm hc⟩, hK, fun q hq ↦ ⟨fun h ↦ ?_, ?_⟩⟩
  · obtain ⟨q', hq', _, hF⟩ :=
      (Base8bBBinom.held_alpha_nonconstant_criterion hn x hnc ha).mp ⟨q, hq, h⟩
    have hFq : NegBinomial.profile x a ≤ L q := hF.trans (h hq')
    have hall {m : ℕ} (hm : ∀ i, x i ≤ m) : L (m, b m) ≤ L q := h (a := (m, b m)) ⟨hm, (hb hm).1⟩
    refine ⟨?_, (uniq hq.1 hq.2).mp fun t ht ↦ h (a := (q.1, t)) ⟨hq.1, ht⟩, hFq,
      fun m _ hm ↦ hall hm⟩
    by_contra! hcon
    rcases hK q hq hcon with h1 | ⟨m, _, hm, h1⟩
    · exact h1.not_ge hFq
    · exact h1.not_ge (hall hm)
  · rintro ⟨_, _, hF, hM⟩ z hz
    change L z ≤ L q
    by_cases hzK : z.1 ≤ K
    · exact ((hb hz.1).2 hz.2).trans (hM _ hzK hz.1)
    · rcases hK z hz (not_le.mp hzK) with h1 | ⟨m, hmK, hm, h1⟩
      · exact h1.le.trans hF
      · exact h1.le.trans (hM m hmK hm)

/-- Nonconstant counts at held alpha: a finite set of sizes, possibly empty, indexes all
global maximizers, one per size. It is nonempty exactly when some conditional optimum
reaches the boundary value. -/
theorem held_alpha_finite_sizes (hn : 0 < n) (x : Fin n → ℕ) (hnc : ∀ c, ¬ ∀ i, x i = c)
    {a : ℝ} (ha : 0 < a) :
    let D : Set (ℕ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ 0 < q.2}
    let L := fun q : ℕ × ℝ ↦ logLik q.1 x a q.2
    ∃ S : Finset ℕ, ∃ b : ℕ → ℝ,
      (∀ m, (∀ i, x i ≤ m) → b m ∈ Ioi 0 ∧
        ∀ c ∈ Ioi 0, IsMaxOn (logLik m x a) (Ioi 0) c ↔ c = b m) ∧
      {q | q ∈ D ∧ IsMaxOn L D q} = (fun m ↦ (m, b m)) '' (S : Set ℕ) ∧
      (S.Nonempty ↔ ∃ m, (∀ i, x i ≤ m) ∧ NegBinomial.profile x a ≤ L (m, b m)) := by
  classical
  intro D L
  obtain ⟨K, b, hb, _, H⟩ := (held_alpha_classification hn x ha).2.2 hnc
  let S := (Finset.range (K+1)).filter fun m ↦ (∀ i, x i ≤ m) ∧ IsMaxOn L D (m, b m)
  have hset : {q | q ∈ D ∧ IsMaxOn L D q} = (fun m ↦ (m, b m)) '' (S : Set ℕ) := by
    ext q
    constructor
    · rintro ⟨hq, hm⟩
      obtain ⟨h1, h2, _⟩ := (H q hq).mp hm
      have he : (q.1, b q.1) = q := Prod.ext rfl h2.symm
      refine ⟨q.1, Finset.mem_coe.mpr (Finset.mem_filter.mpr
        ⟨Finset.mem_range.mpr (Nat.lt_succ_of_le h1), hq.1, ?_⟩), he⟩
      rw [he]; exact hm
    · rintro ⟨m, hm, rfl⟩
      obtain ⟨_, h1, h2⟩ := Finset.mem_filter.mp (Finset.mem_coe.mp hm)
      exact ⟨⟨h1, (hb m h1).1⟩, h2⟩
  refine ⟨S, b, hb, hset, ?_⟩
  have hatt : S.Nonempty ↔ ∃ q ∈ D, IsMaxOn L D q := by
    rw [← Finset.coe_nonempty, ← Set.image_nonempty (f := fun m ↦ (m, b m)), ← hset]
    exact Iff.rfl
  refine hatt.trans ((Base8bBBinom.held_alpha_nonconstant_criterion hn x hnc ha).trans ?_)
  constructor
  · rintro ⟨q, hq, hm, hF⟩
    have he := ((hb q.1 hq.1).2 q.2 hq.2).mp hm
    refine ⟨q.1, hq.1, ?_⟩
    rw [← he]; exact hF
  · rintro ⟨m, hm, hF⟩
    exact ⟨(m, b m), ⟨hm, (hb m hm).1⟩, ((hb m hm).2 _ (hb m hm).1).mpr rfl, hF⟩

end Main

end UnivariateML.AE17BBinomAlpha

end
