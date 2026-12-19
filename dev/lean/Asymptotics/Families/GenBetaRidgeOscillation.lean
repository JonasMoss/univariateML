module

public import Asymptotics.Families.GenBetaRidgeScanIncrement
public import Asymptotics.Families.GenBetaRidgeStrips
public import Asymptotics.Families.GenBetaRidgeUnit

set_option linter.style.header false

/-! # Oscillations of the scan on the log power axis

Fourth moment bounds on short intervals give a uniform tail for the scan
and a modulus estimate with the fourth power of the interval length.

## Deviations

Intervals have length at most one and powers are bounded by sample size.
Only the absolute level bound requires a lower bound on the power.
-/

public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem log_scan_increment (s : IIDSample P (expMeasure 1)) :
    ∃ C : ℝ, 0 < C ∧ ∀ (n : ℕ) (u v : ℝ), v ≤ u + 1 → exp v ≤ (n:ℝ) →
      ∀ a ∈ Icc u v, ∀ b ∈ Icc u v, a ≤ b →
      (∫ w, (scan (fun i : Fin n ↦ s.obs i w) (exp b) -
        scan (fun i : Fin n ↦ s.obs i w) (exp a))^4 ∂P) ≤ C * (b-a)^4 := by
  obtain ⟨C, hc, h⟩ := scan_increment_fourth s
  refine ⟨C, hc, ?_⟩
  intro n u v huv hv a ha b hb hab
  have hl : log (exp b) - log (exp a) ≤ 1 := by
    rw [log_exp, log_exp]
    linarith [ha.1, hb.2]
  simpa only [log_exp] using h n (exp a) (exp b) (exp_pos a) (exp_le_exp.mpr hab)
    ((exp_le_exp.mpr ha.2).trans hv) hl

theorem scan_oscillation (s : IIDSample P (expMeasure 1)) :
    ∃ K : ℝ, 0 < K ∧ ∀ (n : ℕ) (u v R : ℝ), u ≤ v → v ≤ u+1 → exp v ≤ (n:ℝ) → 0 < R →
      P {w | ∃ t ∈ Icc u v, R < |scan (fun i : Fin n ↦ s.obs i w) (exp t) -
        scan (fun i : Fin n ↦ s.obs i w) (exp u)|} ≤ ENNReal.ofReal (K * (v-u)^4 / R^4) := by
  obtain ⟨C, hc, h⟩ := log_scan_increment s
  obtain ⟨K, hk, ht⟩ := interval_increment_tail (P := P) hc
  refine ⟨K, hk, ?_⟩
  intro n u v R huv hl hv hr
  exact ht u v huv (fun t w ↦ scan (fun i : Fin n ↦ s.obs i w) (exp t))
    (fun w ↦ (continuous_scan n _).continuousOn) (fun t _ ↦ scan_memLp_four s n (exp_pos t))
    (h n u v hl hv) R hr

theorem strip_bound (s : IIDSample P (expMeasure 1)) :
    ∃ K : ℝ, 0 < K ∧ StripBound P s K := by
  obtain ⟨C, hc, h⟩ := log_scan_increment s
  obtain ⟨B, _, hb⟩ := scan_fourth s
  obtain ⟨K, hk, ht⟩ := unit_tail (P := P) (hc.trans_le (le_max_left C B))
  refine ⟨K, hk, ?_⟩
  intro n u v R hu hv huv hl hr
  have hu' := (log_pos (show (1:ℝ) < 2 by norm_num)).trans_le hu
  have hn : 0 < (n:ℝ) := by
    by_contra! hn
    rw [le_antisymm hn (Nat.cast_nonneg _), log_zero] at hv
    linarith
  have hv' := (le_log_iff_exp_le hn).mp hv
  refine ht u v huv hl (fun t w ↦ scan (fun i : Fin n ↦ s.obs i w) (exp t))
    (fun w ↦ (continuous_scan n _).continuousOn) (fun t _ ↦ scan_memLp_four s n (exp_pos t))
    ?_ ?_ R hr
  · exact (hb n _ (one_le_exp_iff.mpr hu'.le) ((exp_le_exp.mpr huv).trans hv')).trans
      (le_max_right _ _)
  · intro a ha b hb hab
    exact (h n u v hl hv' a ha b hb hab).trans
      (mul_le_mul_of_nonneg_right (le_max_left _ _) (by positivity))

end Asymptotics.GenBetaRidge
end
