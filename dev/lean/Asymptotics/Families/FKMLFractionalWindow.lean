module

public import Asymptotics.Basic.LogWindow
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic

set_option linter.style.header false

/-! # Cutoffs for the fractional score on the logarithmic window

Choose the cutoff as a negative power of the sample size. Half the
gap between the endpoint exponent and one half absorbs the logarithm
and the constants, leaving polynomial decay in both error terms.

## Deviations

Only the deterministic rate selection is addressed here.
-/

public section

open Real Filter Topology

namespace Asymptotics.FKMLFractional

/-- The same cutoff makes both coefficients of the score change small. -/
theorem change_window {t η K C : ℝ} (ht : 1 / 2 < t) (hη : 0 < η)
    (hK : 0 < K) (hC : 0 < C) :
    ∃ δ : ℝ, 0 < δ ∧ ∀ᶠ n : ℕ in atTop, ∃ ρ : ℝ, 0 < ρ ∧ ρ ≤ 1 ∧
      C * ρ ^ η ≤ ((n : ℝ) ^ δ)⁻¹ ∧
      C * ρ ^ (η - 1) * (K * logWindow n) ≤ ((n : ℝ) ^ (1 - t + δ))⁻¹ := by
  let a := (t - 1 / 2) / 2
  have ha : 0 < a := half_pos (sub_pos.mpr ht)
  let δ := a * η / 2
  have hδ : 0 < δ := by unfold δ; positivity
  refine ⟨δ, hδ, ?_⟩
  have hlog : ∀ᶠ n : ℕ in atTop, C * K * log (n : ℝ) ≤ (n : ℝ) ^ a := by
    filter_upwards [tendsto_natCast_atTop_atTop.eventually
      (((isLittleO_log_rpow_atTop ha).const_mul_left (C * K)).bound one_pos)]
      with n hn
    simpa only [Real.norm_eq_abs, one_mul, abs_of_nonneg (Real.rpow_nonneg
      (Nat.cast_nonneg n) a)] using (le_abs_self _).trans (by simpa using hn :
        |C * K * log (n : ℝ)| ≤ |(n : ℝ) ^ a|)
  filter_upwards [hlog, tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (1 : ℝ)),
    (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop (1 : ℝ)),
    ((tendsto_rpow_atTop hδ).comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop C)] with n hl hn hlog1 hc
  change 1 ≤ log (n : ℝ) at hlog1
  change C ≤ (n : ℝ) ^ δ at hc
  have hn0 := zero_lt_one.trans_le hn
  refine ⟨(n : ℝ) ^ (-a), by positivity,
    Real.rpow_le_one_of_one_le_of_nonpos hn (neg_nonpos.mpr ha.le), ?_, ?_⟩
  · rw [← Real.rpow_mul hn0.le, ← Real.rpow_neg hn0.le]
    calc
      _ ≤ (n : ℝ) ^ δ * (n : ℝ) ^ (-a * η) := by gcongr
      _ = _ := by rw [← Real.rpow_add hn0, show δ + -a * η = -δ by unfold δ; ring]
  · have hsmall : C * K * √(log (n : ℝ)) ≤ (n : ℝ) ^ a := by
      refine le_trans ?_ hl
      gcongr
      exact Real.sqrt_le_iff.mpr ⟨zero_le_one.trans hlog1, by nlinarith⟩
    rw [← Real.rpow_mul hn0.le, ← Real.rpow_neg hn0.le]
    unfold logWindow
    rw [Real.sqrt_div (zero_le_one.trans hlog1), Real.sqrt_eq_rpow (n : ℝ)]
    calc
      _ = C * K * √(log (n : ℝ)) * (n : ℝ) ^ (-a * (η - 1)) / (n : ℝ) ^ (1 / 2 : ℝ) := by ring
      _ ≤ (n : ℝ) ^ a * (n : ℝ) ^ (-a * (η - 1)) / (n : ℝ) ^ (1 / 2 : ℝ) := by gcongr
      _ ≤ _ := by
        rw [← Real.rpow_add hn0, ← Real.rpow_sub hn0]
        apply Real.rpow_le_rpow_of_exponent_le hn
        have h : 2 * a = t - 1 / 2 := by unfold a; ring
        unfold δ
        nlinarith [mul_pos ha hη]

end Asymptotics.FKMLFractional
