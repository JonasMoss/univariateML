module

public import Asymptotics.Families.GB2NormalSample
public import Asymptotics.Families.GB2NormalQuadraticFit

set_option linter.style.header false

/-! # GB2 likelihood comparison in the coordinates of the limit experiment

Errors in twice the log likelihood ratio are relative to squared shape
size. Errors in a difference to the gamma face are relative to the
product of shape size and height. Both statements hold on a growing
window, without assuming a rate for the fitted parameters.

## Deviations

This step removes the nonpolynomial shape terms. It leaves the exact
log-scale shift in the polynomial likelihood.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GB2Normal
open Face GB2NormalQuadratic
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

/-- Twice the log likelihood ratio against the true standard normal. -/
def criterion (f : ℝ → ℝ → ℝ → ℝ → ℝ → ℝ)
    (s : IIDSample P N) (n : ℕ) (w : Ω) (a : Chart) :=
  let (u,v,x,h) := a
  let r := √(n:ℝ)
  2 * ∑ j ∈ Finset.range n, (f (u/r) (exp (v/r)) (x/r) (h/r) (s.obs j w) -
    logDensity 0 1 0 0 (s.obs j w))

def discrepancy (s : IIDSample P N) (n : ℕ) (w : Ω) (a : Chart) :=
  criterion logDensity s n w a - criterion approxLog s n w a

theorem discrepancy_eq (s : IIDSample P N) (n : ℕ) (w : Ω) (u v x h : ℝ) :
    let r := √(n:ℝ)
    discrepancy s n w (u,v,x,h) = 2*totalError s n w (u/r) (exp (v/r)) (x/r) (h/r) := by
  simp only [discrepancy,criterion,totalError,← mul_sub,← Finset.sum_sub_distrib,
    sub_sub_sub_cancel_right]

theorem scaled_expansion [IsProbabilityMeasure P] (s : IIDSample P N) {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let r := √(i.1:ℝ)
      let E := discrepancy s i.1 i.2
      ∀ u v x h : ℝ, |u| ≤ r → |v| ≤ r/2 → 0 ≤ h → |x|+h < δ*r →
        |E (u,v,x,h)| ≤ ε*(|x|+h)^2 ∧
        |E (u,v,x,h)-E (u,v+h/2,x,0)| ≤ ε*h*(|x|+h) := by
  obtain ⟨δ,hd,H⟩ := sample_expansion s (show 0 < ε/2 by positivity)
  refine ⟨δ,hd,?_⟩
  filter_upwards [H,highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hi hn
  intro r E u v x h hu hv hh hx
  have hr : 0 < r := sqrt_pos.mpr (by exact_mod_cast hn)
  have hs : (i.1:ℝ) = r^2 := (sq_sqrt (by positivity)).symm
  have hM : |u/r| ≤ 1 := by rw [abs_div,abs_of_pos hr]; exact (div_le_one hr).mpr hu
  have hV : 1/2 ≤ exp (v/r) := by
    have h1 : -1/2 ≤ v/r := (le_div_iff₀ hr).mpr (by linarith [(abs_le.mp hv).1])
    linarith [add_one_le_exp (v/r)]
  have hx' : |x/r| + h/r < δ := by
    rw [abs_div,abs_of_pos hr,← add_div]
    exact (div_lt_iff₀ hr).mpr hx
  obtain ⟨A,D⟩ := hi _ _ _ _ hM hV (div_nonneg hh hr.le) hx'
  change |discrepancy s i.1 i.2 (u,v,x,h)| ≤ _ ∧
    |discrepancy s i.1 i.2 (u,v,x,h) - discrepancy s i.1 i.2 (u,v+h/2,x,0)| ≤ _
  rw [discrepancy_eq,discrepancy_eq]
  change |2*totalError s i.1 i.2 (u/r) (exp (v/r)) (x/r) (h/r)| ≤ _ ∧
    |2*totalError s i.1 i.2 (u/r) (exp (v/r)) (x/r) (h/r) -
      2*totalError s i.1 i.2 (u/r) (exp ((v+h/2)/r)) (x/r) (0/r)| ≤ _
  rw [show (v+h/2)/r = v/r+h/r/2 by ring,exp_add,zero_div,← mul_sub,
    abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
  constructor
  · refine (mul_le_mul_of_nonneg_left A (by norm_num : (0:ℝ) ≤ 2)).trans_eq ?_
    rw [abs_div,abs_of_pos hr,hs]; field_simp
  · refine (mul_le_mul_of_nonneg_left D (by norm_num : (0:ℝ) ≤ 2)).trans_eq ?_
    rw [abs_div,abs_of_pos hr,hs]; field_simp

end
end Asymptotics.GB2Normal
end
