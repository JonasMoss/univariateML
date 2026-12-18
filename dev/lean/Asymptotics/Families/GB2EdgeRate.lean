module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic
public import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # The bulk exponential rate at a GB2 edge

The loss from changing the fitted exponential rate controls a squared
difference of square roots. A vanishing loss then makes the rate
difference negligible on the root sample size scale.

## Deviations

The comparison is deterministic. The sample is measured relative to
the hard contact, and both rates converge to one in standardized units.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def loss (n : ℕ) (ρ r : ℝ) := (n : ℝ) * (ρ/r - 1 - log (ρ/r))

theorem loss_lower (n : ℕ) {ρ r : ℝ} (hρ : 0 < ρ) (hr : 0 < r) :
    (√(n : ℝ) * (√(ρ/r) - 1)) ^ 2 ≤ loss n ρ r := by
  have hx := div_pos hρ hr
  have h := log_le_sub_one_of_pos (sqrt_pos.mpr hx)
  rw [log_sqrt hx.le] at h
  rw [mul_pow,sq_sqrt (Nat.cast_nonneg n),loss]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg n)
  nlinarith [sq_sqrt hx.le]

theorem loss_nonneg (n : ℕ) {ρ r : ℝ} (hρ : 0 < ρ) (hr : 0 < r) :
    0 ≤ loss n ρ r :=
  (sq_nonneg _).trans (loss_lower n hρ hr)

theorem loss_self (n : ℕ) {r : ℝ} (hr : 0 < r) : loss n r r = 0 := by
  simp [loss,hr.ne']

/-- Loss relative to the hard fit of the bulk rate for a fixed total depth. -/
theorem baseline_loss (n : ℕ) {ρ r t : ℝ} (hρ : 0 < ρ) (hr : 0 < r)
    (ht : t = n / r) :
    (n * log r - r*t) - (n * log ρ - ρ*t) = loss n ρ r := by
  rw [ht,loss,log_div hρ.ne' hr.ne']
  field_simp
  ring

theorem baseline_loss_sum {n : ℕ} (y : ℕ → ℝ) {ρ r : ℝ} (hρ : 0 < ρ) (hr : 0 < r)
    (ht : ∑ i ∈ Finset.range n, y i = n / r) :
    (∑ i ∈ Finset.range n, (log r - r*y i)) -
      (∑ i ∈ Finset.range n, (log ρ - ρ*y i)) = loss n ρ r := by
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
    ← Finset.mul_sum]
  exact baseline_loss n hρ hr ht

theorem rate_equivalent {N : ℕ → ℕ} {ρ r : ℕ → ℝ} (hρ : ∀ n, 0 < ρ n)
    (hr : ∀ n, 0 < r n) (tρ : Tendsto ρ atTop (𝓝 1)) (tr : Tendsto r atTop (𝓝 1))
    (hl : Tendsto (fun n ↦ loss (N n) (ρ n) (r n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ √(N n : ℝ) * (ρ n - r n)) atTop (𝓝 0) := by
  have hs : Tendsto (fun n ↦ √(N n : ℝ) * (√(ρ n / r n) - 1)) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_abs_tendsto_zero]
    have hlim := hl.sqrt
    rw [sqrt_zero] at hlim
    refine squeeze_zero (fun _ ↦ abs_nonneg _) (fun n ↦ ?_) hlim
    simpa only [sqrt_sq_eq_abs, Function.comp_apply] using
      sqrt_le_sqrt (loss_lower (N n) (hρ n) (hr n))
  have ht := (hs.mul ((tρ.div tr one_ne_zero).sqrt.add_const 1)).mul tr
  rw [zero_mul,zero_mul] at ht
  apply ht.congr
  intro n
  rw [mul_assoc (√(N n : ℝ)), Pi.div_apply, mul_comm (_ - 1), ← sq_sub_sq,
    sq_sqrt (div_pos (hρ n) (hr n)).le]
  have h := hr n
  field_simp

end
end Asymptotics.GB2Edge
end
