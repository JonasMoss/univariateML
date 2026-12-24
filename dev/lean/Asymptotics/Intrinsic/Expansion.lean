module

public import Asymptotics.Intrinsic.Drift
import all Asymptotics.Intrinsic.Drift
import all Asymptotics.Local.RootDensityRatio
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-!
# Finite sample expansion of the square-root contrast

Specialize the power-series bound also used in Edge.CriticalExpansion
to doubled root increments. A bound on these increments implies clearance
of the observed support as well as a quantitative expansion.

## Deviations

The maximum observed increment, empirical linear term and quadratic
variation must be controlled separately. This is a deterministic reduction,
not yet a uniform probabilistic LAN theorem.
-/

public section

open MeasureTheory Asymptotics.LocalRootExtended

namespace Asymptotics.Intrinsic

/-- A second order bound for one doubled root increment. -/
theorem log_cubic {g ρ : ℝ} (hg : |g| ≤ ρ) (hρ : ρ ≤ 1) :
    |2 * Real.log (1 + g / 2) - g + g ^ 2 / 4| ≤ ρ * g ^ 2 / 2 := by
  have hu : |g / 2| ≤ ρ / 2 := by
    rw [abs_div, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
    exact div_le_div_of_nonneg_right hg (by norm_num)
  have hh : 0 < 1 - |g / 2| := by linarith
  have ht : |g / 2| ^ 3 / (1 - |g / 2|) ≤ ρ * (g / 2) ^ 2 := by
    apply (div_le_iff₀ hh).mpr
    rw [pow_succ, sq_abs]
    have h0 := (abs_nonneg g).trans hg
    nlinarith only [mul_le_mul_of_nonneg_left hu (sq_nonneg (g / 2)),
      mul_le_mul_of_nonneg_left (show |g / 2| ≤ 1 / 2 by linarith)
        (show 0 ≤ ρ * (g / 2) ^ 2 by positivity)]
  rw [show 2 * Real.log (1 + g / 2) - g + g ^ 2 / 4 =
    2 * (-(g / 2) + (g / 2) ^ 2 / 2 + Real.log (1 + g / 2)) by ring,
    abs_mul, abs_of_pos (by norm_num : (0 : ℝ) < 2)]
  -- Keep the half increment opaque in the power-series identity.
  have aux (u : ℝ) (hu' : |u| < 1) :
      |-u + u ^ 2 / 2 + Real.log (1 + u)| ≤ |u| ^ 3 / (1 - |u|) := by
    have ha := Real.abs_log_sub_add_sum_range_le (show |-u| < 1 by rwa [abs_neg]) 2
    norm_num [Finset.sum_range_succ] at ha
    exact ha
  linarith only [(aux (g / 2) (by linarith)).trans ht]

variable {X ι : Type*} {p q : X → ℝ}

/-- Small increments force positive trial densities at all observations. -/
theorem observed_log {y : X} (hp : 0 < p y) (hq : 0 ≤ q y)
    (hg : |increment p q y| ≤ 1) :
    0 < q y ∧ Real.log (q y) - Real.log (p y) =
      2 * Real.log (1 + increment p q y / 2) := by
  have hr : 1 + increment p q y / 2 = Real.sqrt (q y / p y) := by
    rw [increment, densityRatio, ite_eq_left hp]
    ring
  have hpos : 0 < q y := by
    by_contra! hn
    rw [le_antisymm hn hq, zero_div, Real.sqrt_zero] at hr
    linarith [(abs_le.mp hg).1]
  refine ⟨hpos, ?_⟩
  rw [hr, Real.log_sqrt (div_nonneg hq hp.le), Real.log_div hpos.ne' hp.ne']
  ring

/-- If the centered linear term approximates the score and the quadratic
sum approximates four times the drift magnitude, the two halves of the
log-likelihood curvature combine. Here a is n times Hellinger squared. -/
theorem expansion_bound (s : Finset ι) (x : ι → X) {a score ε δ ρ : ℝ}
    (hp : ∀ i ∈ s, 0 < p (x i)) (hq : ∀ i ∈ s, 0 ≤ q (x i))
    (hmax : ∀ i ∈ s, |increment p q (x i)| ≤ ρ) (hρ : ρ ≤ 1)
    (hlin : |(∑ i ∈ s, increment p q (x i)) + a - score| ≤ ε)
    (hvar : |(∑ i ∈ s, increment p q (x i) ^ 2) - 4 * a| ≤ δ) :
    |(∑ i ∈ s, (Real.log (q (x i)) - Real.log (p (x i)))) - score + 2 * a| ≤
      ε + δ / 4 + ρ * (∑ i ∈ s, increment p q (x i) ^ 2) / 2 := by
  let g := fun i ↦ increment p q (x i)
  let L := fun i ↦ Real.log (q (x i)) - Real.log (p (x i))
  have herr : |∑ i ∈ s, (L i - g i + g i ^ 2 / 4)| ≤
      ∑ i ∈ s, ρ * g i ^ 2 / 2 := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    refine Finset.sum_le_sum fun i hi ↦ ?_
    unfold L g
    rw [(observed_log (p := p) (q := q) (hp i hi) (hq i hi) ((hmax i hi).trans hρ)).2]
    exact log_cubic (hmax i hi) hρ
  rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.sum_div,
    ← Finset.sum_div, ← Finset.mul_sum] at herr
  unfold L g at herr
  apply abs_le.mpr
  constructor <;> linarith only [(abs_le.mp herr).1, (abs_le.mp herr).2,
    (abs_le.mp hlin).1, (abs_le.mp hlin).2, (abs_le.mp hvar).1, (abs_le.mp hvar).2]

end Asymptotics.Intrinsic

end
