module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.Calculus.Deriv.Polynomial
public import Mathlib.Analysis.Calculus.LocalExtr.Basic
public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.MeasureTheory.Integral.Bochner.Basic

import Mathlib.Tactic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! The Poisson supporting inequality and its adjacent-count case. -/

@[expose] public section

namespace UnivariateML.J4PoissonSupport

open MeasureTheory Real Set

/-- A strict supporting inequality for the sum of mass ratios gives
strictly smaller log likelihood for a mixture. Each ratio divides the
component mass by the positive reference mass at an observation. -/
theorem log_ratios_of_mixture {n : ℕ} {μ : Measure ℝ} [IsProbabilityMeasure μ]
    (R : Fin n → ℝ → ℝ) (hR : ∀ i, Integrable (R i) μ)
    (hpos : ∀ i, 0 < ∫ t, R i t ∂μ)
    (hle : ∀ᵐ t ∂μ, (∑ i, R i t) ≤ (n : ℝ))
    (hlt : μ {t | (∑ i, R i t) < (n : ℝ)} ≠ 0) :
    (∑ i, log (∫ t, R i t ∂μ)) < 0 := by
  have hs : Integrable (fun t ↦ ∑ i, R i t) μ :=
    integrable_finsetSum Finset.univ (fun i _ ↦ hR i)
  have hnon : 0 ≤ᵐ[μ] fun t ↦ (n : ℝ) - ∑ i, R i t := hle.mono fun _ h ↦ sub_nonneg.mpr h
  have hin : Integrable (fun t ↦ (n : ℝ) - ∑ i, R i t) μ :=
    (integrable_const _).sub hs
  have hgt : 0 < ∫ t, ((n : ℝ) - ∑ i, R i t) ∂μ := by
    apply (integral_pos_iff_support_of_nonneg_ae hnon hin).mpr
    refine lt_of_lt_of_le (pos_iff_ne_zero.mpr hlt) (measure_mono ?_)
    intro t ht
    exact (sub_pos.mpr ht).ne'
  have hsum : (∑ i, ∫ t, R i t ∂μ) < (n : ℝ) := by
    rw [integral_sub (integrable_const _) hs, integral_finsetSum Finset.univ
      (fun i _ ↦ hR i), integral_const] at hgt
    simpa only [probReal_univ, one_smul, sub_pos] using hgt
  calc
    (∑ i, log (∫ t, R i t ∂μ)) ≤ ∑ i, ((∫ t, R i t ∂μ) - 1) :=
      Finset.sum_le_sum fun i _ ↦ log_le_sub_one_of_pos (hpos i)
    _ < 0 := by simpa [Finset.sum_sub_distrib] using sub_neg.mpr hsum

/-- On adjacent counts, the Poisson supporting function never exceeds one.
The mean is the lower count plus the upper count's share. Comparison is
strict away from the mean. -/
theorem adjacent_counts (k : ℕ) {w : ℝ} (hw : w ∈ Ioc (0 : ℝ) 1) :
    let μ := (k : ℝ) + w
    ∀ t ≥ (0 : ℝ),
      exp (μ-t) * (t/μ)^k * (1-w + w*(t/μ)) ≤ 1 ∧
      (t ≠ μ → exp (μ-t) * (t/μ)^k * (1-w + w*(t/μ)) < 1) := by
  intro μ t ht
  have hμ : 0 < μ := by dsimp [μ]; positivity [hw.1]
  rcases ht.eq_or_lt with he | ht'
  · subst t
    cases k with
    | zero =>
      dsimp [μ]
      have h := add_one_lt_exp (show -w ≠ 0 from neg_ne_zero.mpr hw.1.ne')
      have hh : 1-w < exp (-w) := by linarith
      have hlt : exp w * (1-w) < 1 := by
        simpa only [← exp_add, add_neg_cancel, exp_zero] using
          mul_lt_mul_of_pos_left hh (exp_pos w)
      simp only [Nat.cast_zero, zero_add, sub_zero, zero_div, pow_zero, mul_one, mul_zero, add_zero]
      exact ⟨hlt.le, fun _ ↦ hlt⟩
    | succ k => simp
  · let z := t/μ
    let A := 1-w+w*z
    have hz : 0 < z := div_pos ht' hμ
    have hA : 0 < A := add_pos_of_nonneg_of_pos (sub_nonneg.mpr hw.2) (mul_pos hw.1 hz)
    have hLog : (k : ℝ) * log z ≤ (k : ℝ) * (z-1) :=
      mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos hz) (Nat.cast_nonneg _)
    have hSum : μ-t + (k : ℝ)*(z-1)+(A-1) = 0 := by
      have htz : μ*z = t := mul_div_cancel₀ _ hμ.ne'
      calc
        _ = μ*z-t := by dsimp [A, μ]; ring
        _ = 0 := sub_eq_zero.mpr htz
    have hExp : exp (μ-t) * z^k * A = exp (μ-t + (k : ℝ)*log z + log A) := by
      rw [exp_add, exp_add, ← log_pow, exp_log (pow_pos hz _), exp_log hA]
    change exp (μ-t) * z^k * A ≤ 1 ∧ _
    rw [hExp, exp_le_one_iff]
    refine ⟨by linarith [log_le_sub_one_of_pos hA], ?_⟩
    intro hne
    have hne' : A ≠ 1 := by
      intro h
      have hz' : z = 1 := by
        have hprod : w*(z-1) = 0 := by dsimp [A] at h; linarith
        exact sub_eq_zero.mp ((mul_eq_zero.mp hprod).resolve_left hw.1.ne')
      exact hne ((div_eq_one_iff_eq hμ.ne').mp hz')
    rw [exp_lt_one_iff]
    linarith [log_lt_sub_one_of_pos hA hne']

open Polynomial Filter
open scoped Topology

private theorem support_tail (P : ℝ[X]) (μ : ℝ) :
    Tendsto (fun t ↦ exp (μ-t) * P.eval t) atTop (𝓝 0) := by
  induction P using Polynomial.induction_on' with
  | add P Q hP hQ =>
    simpa only [eval_add, mul_add, add_zero] using hP.add hQ
  | monomial k a =>
    have h := (tendsto_pow_mul_exp_neg_atTop_nhds_zero k).const_mul (exp μ * a)
    rw [mul_zero] at h
    refine h.congr fun t ↦ ?_
    simp only [eval_monomial, sub_eq_add_neg, exp_add]
    ring

/-- Endpoint and critical-point comparisons suffice for the Poisson
support test. The set of positive critical candidates is finite whenever
the comparison polynomial is nonzero. -/
theorem endpoint_and_roots (P : ℝ[X]) (μ : ℝ) (hP : P ≠ 0) :
    let D := fun t ↦ exp (μ-t) * P.eval t
    ({t : ℝ | 0 < t ∧ (P.derivative - P).eval t = 0}).Finite ∧
    ((∀ t ≥ (0 : ℝ), D t ≤ 1) ↔
      D 0 ≤ 1 ∧ ∀ t > 0, (P.derivative - P).eval t = 0 → D t ≤ 1) := by
  intro D
  refine ⟨?_, fun h ↦ ⟨h 0 le_rfl, fun t ht _ ↦ h t ht.le⟩, ?_⟩
  · refine (Polynomial.finite_setOfPred_isRoot (p := P.derivative-P) ?_).subset ?_
    swap
    · intro t ht
      exact ht.2
    intro h
    have he := sub_eq_zero.mp h
    by_cases hz : P.natDegree = 0
    · exact hP (he.symm.trans (Polynomial.derivative_eq_zero.mpr hz))
    · exact (Polynomial.natDegree_derivative_lt hz).ne (congrArg Polynomial.natDegree he)
  · rintro ⟨h0, hR⟩ t ht
    by_contra! h
    obtain ⟨T, hT⟩ := eventually_atTop.mp ((support_tail P μ).eventually (Iio_mem_nhds zero_lt_one))
    let U := max T (t+1)
    have htU : t < U := (lt_add_one t).trans_le (le_max_right _ _)
    have hU : D U < 1 := hT _ (le_max_left _ _)
    have hcont : Continuous D := by
      exact (continuous_exp.comp (continuous_const.sub continuous_id)).mul P.continuous
    obtain ⟨s, hs, hm⟩ := isCompact_Icc.exists_isMaxOn ⟨t,ht,htU.le⟩ hcont.continuousOn
    have hmax : 1 < D s := h.trans_le (hm (show t ∈ Icc 0 U from ⟨ht,htU.le⟩))
    have hs0 : 0 < s := lt_of_le_of_ne hs.1 (by rintro rfl; exact hmax.not_ge h0)
    have hsU : s < U := lt_of_le_of_ne hs.2 (by rintro rfl; exact hmax.not_gt hU)
    have hp : IsLocalMax D s := hm.isLocalMax (Icc_mem_nhds hs0 hsU)
    have hd : HasDerivAt D (exp (μ-s) * (P.derivative-P).eval s) s := by
      convert (((hasDerivAt_const s μ).sub (hasDerivAt_id s)).exp.mul (P.hasDerivAt s)) using 1
      · rfl
      · simp only [eval_sub, zero_sub, Pi.sub_apply, id_eq]
        ring
    have hroot : (P.derivative-P).eval s = 0 :=
      (mul_eq_zero.mp (hd.deriv.symm.trans hp.deriv_eq_zero)).resolve_left (exp_pos _).ne'
    exact hmax.not_ge (hR _ hs0 hroot)

end UnivariateML.J4PoissonSupport
end
