module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.Real.Sqrt
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# A logarithmic localization radius

A quadratic gap beyond a sufficiently large multiple of √(log n / n)
beats any fixed polynomial after taking the nth power. The bound allows
an additive error of order 1/n² in the base.

## Deviations

None. The radius multiplier depends on the gap constant and the degree.
-/

@[expose] public section

open Real Filter Topology

namespace Asymptotics

noncomputable def logWindow (n : ℕ) := Real.sqrt (Real.log (n : ℝ) / (n : ℝ))

theorem logWindow_tendsto : Tendsto logWindow atTop (𝓝 0) := by
  have h := isLittleO_log_id_atTop.tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop
  unfold logWindow
  simpa only [Function.comp_def, id_eq, Real.sqrt_zero] using
    (Real.continuous_sqrt.tendsto 0).comp h

theorem logWindow_exp_bound {c : ℝ} (hc : 0 < c) (d : ℕ) :
    ∃ K > 0, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, 0 ≤ b →
      b ≤ 1 - c * (K * logWindow n) ^ 2 + ((n : ℝ) ^ 2)⁻¹ →
      b ^ n ≤ ((n : ℝ) ^ (d + 1))⁻¹ := by
  let K := Real.sqrt (((d : ℝ) + 2) / c)
  have hK : 0 < K := by unfold K; positivity
  have hK2 : K ^ 2 = ((d : ℝ) + 2) / c := Real.sq_sqrt (by positivity)
  refine ⟨K, hK, ?_⟩
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (1 : ℝ)),
    (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop (1 : ℝ))] with n hn hl
  intro b hb hle
  change 1 ≤ log (n : ℝ) at hl
  have hn' : 0 < (n : ℝ) := zero_lt_one.trans_le hn
  have hw : logWindow n ^ 2 = log (n : ℝ) / n :=
    Real.sq_sqrt (div_nonneg (zero_le_one.trans hl) hn'.le)
  have he : (n : ℝ) * (b - 1) ≤ -(((d + 1 : ℕ) : ℝ) * log (n : ℝ)) := by
    calc
      _ ≤ (n : ℝ) * (1 - c * (K * logWindow n) ^ 2 + ((n : ℝ) ^ 2)⁻¹ - 1) :=
        mul_le_mul_of_nonneg_left (sub_le_sub hle le_rfl) hn'.le
      _ = -((d : ℝ) + 2) * log (n : ℝ) + (n : ℝ)⁻¹ := by
        rw [mul_pow, hK2, hw]
        field_simp
        ring
      _ ≤ _ := by
        rw [Nat.cast_add, Nat.cast_one]
        linarith only [(inv_le_one_of_one_le₀ hn).trans hl]
  calc
    b ^ n ≤ exp (b - 1) ^ n := pow_le_pow_left₀ hb
      (by simpa using Real.add_one_le_exp (b - 1)) _
    _ = exp ((n : ℝ) * (b - 1)) := (Real.exp_nat_mul _ _).symm
    _ ≤ exp (-(((d + 1 : ℕ) : ℝ) * log (n : ℝ))) := Real.exp_le_exp.mpr he
    _ = _ := by rw [Real.exp_neg, Real.exp_nat_mul, Real.exp_log hn']

end Asymptotics

end
