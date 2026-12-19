module

public import Asymptotics.Families.GenBetaRidgeLift
public import Asymptotics.Families.GenBetaRidgeVariance
public import Asymptotics.Families.GenBetaRidgeResult

import all Asymptotics.Families.GenBetaRidgeWindow

set_option linter.style.header false

/-! # Exponential moments on the central window

The mixed log gamma estimate yields Gaussian exponential moments
up to twice the square root of the log log radius, with a common
vanishing error in the logarithm.

## Deviations

Only positive tilts are needed for the peak lower bound. This is a
moment estimate and does not entail a Gaussian approximation in law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

variable {n : ℕ} {ε : ℝ}

def Moderate (n : ℕ) (ε : ℝ) : Prop :=
  ∀ a ∈ powers n, ∀ w : ℝ, 0 ≤ w → w ≤ 2 * sqrt (radius n) →
    stepSize n a w * center (1 / a) ≤ 1 / 2 ∧
      |n * cost a 0 (stepSize n a w) - w^2 / 2| ≤ ε

theorem moderate :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, 0 ≤ err n ∧ Moderate n (err n) := by
  obtain ⟨C, hC, hB⟩ := partition_bound
  refine ⟨fun n ↦ tolerance C (radius n) (small n), tolerance_zero C, ?_⟩
  have ht : Tendsto (fun n ↦ radius n * small n * |deriv psi 1|) atTop (𝓝 0) := by
    simpa only [pow_one, zero_mul] using
      (radius_power_zero (k := 1) (by decide)).mul_const |deriv psi 1|
  filter_upwards [central_window info_pos, radius_atTop.eventually (eventually_ge_atTop 4),
    ht.eventually (ge_mem_nhds (show (0 : ℝ) < 1 / 2 by norm_num))] with n hn hr ht'
  obtain ⟨_, hR, hs, h⟩ := hn
  have hi := info_pos
  have hr' := one_pos.trans_le hR
  refine ⟨by unfold tolerance small; positivity, ?_⟩
  rintro _ ⟨t, hwin, rfl⟩ w hw hw'
  have ha := h t hwin
  have hp := exp_pos t
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr ha.sample
  have hw'' : |w| ≤ radius n := by
    rw [abs_of_nonneg hw]
    refine hw'.trans (le_of_sq_le_sq ?_ hr'.le)
    rw [mul_pow, sq_sqrt hr'.le]
    nlinarith
  constructor
  · have hv : stepSize n (exp t) w ≤ radius n * small n :=
      (le_abs_self _).trans (scaled_small (by positivity) ha.edge hw'')
    obtain ⟨h₁,h₂⟩ := center_bounds hp
    have hc : center (1 / exp t) ≤ |deriv psi 1| :=
      h₂.trans ((div_le_div_of_nonneg_right (le_abs_self _) hp.le).trans
        (div_le_self (abs_nonneg _) ha.power))
    exact (mul_le_mul hv hc h₁ (mul_nonneg hr'.le ha.small.le)).trans ht'
  have he := scaled_partition (v := 0) hi hC hB ha hR hs (by simpa using hr'.le) hw''
  simp only [zero_div, add_zero, one_mul] at he
  rw [cost, add_zero, Real.log_one, sub_zero, zero_add, mul_neg, sub_eq_add_neg, ← neg_add, abs_neg]
  refine he.trans ?_
  unfold tolerance
  linarith only [show 0 ≤ radius n ^ 3 * small n from mul_nonneg (by positivity) ha.small.le]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem Moderate.mgf (hm : Moderate n ε) (s : IIDSample P (expMeasure 1))
    {a : ℝ} (ha : a ∈ powers n) (w : ℝ) (hw : 0 ≤ w) (hw' : w ≤ 2 * sqrt (radius n)) :
    Integrable (fun ω ↦ exp (w * scanVar s n a ω)) P ∧
      exp (w ^ 2 / 2 - ε) ≤ (∫ ω, exp (w * scanVar s n a ω) ∂P) ∧
      (∫ ω, exp (w * scanVar s n a ω) ∂P) ≤ exp (w ^ 2 / 2 + ε) := by
  obtain ⟨hi, he⟩ := scan_mgf (n := n) s (power_pos ha) hw
  refine ⟨hi, ?_⟩
  rw [he, exp_le_exp, exp_le_exp]
  obtain ⟨h₁, h₂⟩ := abs_le.mp (hm _ ha w hw hw').2
  constructor <;> linarith

end
end Asymptotics.GenBetaRidge
end
