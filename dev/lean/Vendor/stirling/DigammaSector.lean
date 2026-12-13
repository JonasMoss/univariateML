/-
Copyright (c) 2026 The Tau Ceti contributors. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
The derivative calculation is adapted from TauCeti's Stirling/Polygamma.lean.
-/
module

public import TauCeti.Analysis.SpecialFunctions.Gamma.Stirling.Sector
public import UnivariateML.Generic.DigammaSubstitutionSector
public import Mathlib.Analysis.SpecialFunctions.Gamma.Digamma
public import Mathlib.NumberTheory.ZetaValues
import TauCeti.Analysis.Calculus.Deriv.ZPow
import TauCeti.NumberTheory.ZetaValues
import TauCeti.Analysis.SpecialFunctions.Gamma.Digamma
import TauCeti.Analysis.Complex.Sector.Bounds
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Tactic

/-!
# Even-order factorial bounds for the complex digamma expansion

On a closed sector away from the negative real axis the error after the linear
term and the powers 2 through 2n-2 is bounded by a constant times
A^(2n) (2n)! ‖1/z‖^(2n). No conclusion at the pole is needed.
-/

public section

namespace UnivariateML.DigammaSector
open Real TauCeti Filter
open scoped Nat

/-- Holomorphy of the reciprocal-argument digamma gap on the slit plane. -/
theorem differentiableAt_U (s : ℂ) (hs : s⁻¹ ∈ Complex.slitPlane) :
    DifferentiableAt ℂ (fun t : ℂ ↦ Complex.log t⁻¹ - Complex.digamma t⁻¹) s := by
  have hnp : ∀ n : ℕ, s⁻¹ ≠ -(n : ℂ) := by
    intro n hn
    rcases Complex.mem_slitPlane_iff.mp hs with h | h
    · rw [hn, Complex.neg_re, Complex.natCast_re] at h
      linarith [Nat.cast_nonneg (α := ℝ) n]
    · exact h (by simp [hn])
  have hs0 : s ≠ 0 := by simpa using Complex.slitPlane_ne_zero hs
  exact ((Complex.hasDerivAt_log hs).differentiableAt.sub
    (Complex.analyticAt_digamma hnp).differentiableAt).comp s (differentiableAt_inv hs0)

private theorem term_deriv {𝕜 : Type*} [NontriviallyNormedField 𝕜] [CharZero 𝕜]
    {n : ℕ} (hn : 1 ≤ n) {z : 𝕜} (hz : z ≠ 0) :
    HasDerivAt (fun t : 𝕜 ↦ stirlingTerm n t)
      (-((bernoulli (2 * n) : 𝕜) / ((2 * n : 𝕜) * z ^ (2 * n)))) z := by
  have h₂ : 2 * (n : 𝕜) - 1 ≠ 0 :=
    sub_ne_zero.mpr (by exact_mod_cast (by omega : 2 * n ≠ 1))
  let c : 𝕜 := (bernoulli (2 * n) : 𝕜) / ((2 * n : 𝕜) * (2 * (n : 𝕜) - 1))
  have hd := HasDerivAt.const_div_pow (hasDerivAt_id z) hz c (2 * n - 1)
  refine (hd.congr_of_eventuallyEq (Eventually.of_forall fun t ↦ ?_)).congr_deriv ?_
  · simp only [stirlingTerm_def, c, id_eq, div_eq_mul_inv, mul_inv]
    ring
  · have hpow : z ^ (2 * n - 1 + 1) = z ^ (2 * n) := by congr 1; omega
    rw [id_eq, hpow, Nat.cast_sub (by omega : 1 ≤ 2 * n)]
    push_cast
    dsimp only [c]
    field_simp

private theorem bern_bound (k : ℕ) : |(bernoulli k : ℝ)| ≤ 4 * k ! := by
  have hb := abs_bernoulliFun_le_four_mul_factorial_div k (x := 0) ⟨le_rfl, zero_le_one⟩
  rw [bernoulliFun_eval_zero] at hb
  exact hb.trans (div_le_self (by positivity) (one_le_pow₀ (by linarith [pi_gt_three])))

/-- The first omitted Bernoulli term gives an explicit sector bound. -/
theorem remainder_lt {n : ℕ} (hn : 1 ≤ n) {z : ℂ} {δ : ℝ}
    (hδ : 0 < δ) (hz : |z.arg| ≤ π - δ) (hz0 : z ≠ 0) :
    ‖Complex.log z - Complex.digamma z - (2 * z)⁻¹ -
      ∑ j ∈ Finset.Ico 1 n, (bernoulli (2 * j) : ℂ) / ((2 * j : ℂ) * z ^ (2 * j))‖ <
    |(bernoulli (2 * n) : ℝ) / ((2 * n : ℝ) * ‖z‖ ^ (2 * n))| /
      sin (δ / 2) ^ (2 * n + 1) := by
  have h := norm_iteratedDeriv_stirlingSeriesRemainder_lt_of_abs_arg_le hn 1 hδ hz hz0
  have hs : z ∈ Complex.slitPlane := Complex.mem_slitPlane_of_abs_arg_le hδ hz hz0
  have ht : HasDerivAt (stirlingSeriesRemainder n) _ z :=
    ((hasDerivAt_stirlingRemainder hs).sub
      (HasDerivAt.fun_sum (u := Finset.Ico 1 n) fun j hj ↦
        term_deriv (Finset.mem_Ico.mp hj).1 hz0)).congr_of_eventuallyEq
      (Eventually.of_forall fun _ ↦ by simp only [stirlingSeriesRemainder_def, Pi.sub_apply])
  rw [iteratedDeriv_one, iteratedDeriv_one, ht.deriv,
    (term_deriv hn (norm_ne_zero_iff.mpr hz0)).deriv, abs_neg, Finset.sum_neg_distrib] at h
  rw [← norm_neg]
  convert h using 2
  ring

/-- The sector bound at every positive even order, with explicit constants. -/
theorem remainder_le {n : ℕ} (hn : 1 ≤ n) {z : ℂ} {δ : ℝ}
    (hδ : 0 < δ) (hz : |z.arg| ≤ π - δ) (hz0 : z ≠ 0) :
    ‖Complex.log z - Complex.digamma z - (2 * z)⁻¹ -
      ∑ j ∈ Finset.Ico 1 n, (bernoulli (2 * j) : ℂ) / ((2 * j : ℂ) * z ^ (2 * j))‖ ≤
    (4 / sin (δ / 2)) * (sin (δ / 2))⁻¹ ^ (2 * n) * (2 * n)! * ‖z⁻¹‖ ^ (2 * n) := by
  have hs : 0 < sin (δ / 2) := sin_pos_of_pos_of_lt_pi (by positivity)
    (by linarith [abs_nonneg z.arg, pi_pos])
  have hn' : (1 : ℝ) ≤ 2 * n := by exact_mod_cast (by omega : 1 ≤ 2 * n)
  have hz' := norm_pos_iff.mpr hz0
  refine (remainder_lt hn hδ hz hz0).le.trans ?_
  rw [abs_div, abs_of_pos (by positivity : (0 : ℝ) < 2 * n * ‖z‖ ^ (2 * n)), norm_inv]
  calc
    _ ≤ 4 * (2 * n)! / (1 * ‖z‖ ^ (2 * n)) / sin (δ / 2) ^ (2 * n + 1) := by
      gcongr
      exact bern_bound _
    _ = _ := by rw [pow_succ, inv_pow, inv_pow]; field_simp

/-- The Stirling estimate discharges the even-order hypothesis of the main library. -/
theorem evenBound : DigammaExpansion.EvenBound :=
  @remainder_le

/-- The reciprocal digamma gap has a scalar expansion in the sense used
by the project's flatness theorem, without extra analytic hypotheses. -/
theorem expansion : FlatExpansion.Expansion DigammaExpansion.U :=
  DigammaExpansion.expansion evenBound differentiableAt_U
    (a := 3 / 2) (by norm_num) (by norm_num)

/-- The sector germ after linear or quadratic scaling by a positive
analytic unit, using the isolated Stirling bound and holomorphy. -/
theorem germ {r : ℕ} {a : ℝ} {y₀ : ℂ} {f : ℂ × ℂ → ℂ}
    (hr : r = 1 ∨ r = 2) (ha : 0 < a) (ha' : a * r < 2)
    (hf : AnalyticAt ℂ f (0, y₀)) (h₀ : 0 < (f (0, y₀)).re) (h₁ : (f (0, y₀)).im = 0) :
    SectorSeries.Germ r a y₀ (fun z ↦ DigammaExpansion.U (z.1 ^ r * f z)) :=
  SectorSeries.Germ.digamma evenBound differentiableAt_U hr ha ha' hf h₀ h₁

end UnivariateML.DigammaSector
