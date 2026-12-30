module

public import Asymptotics.Families.PowbendStableAtomless
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Moving thresholds for the stable rank comparison

The compensating function cancels the linear term of the tilted
first moment at the origin. The same decreasing envelopes as for
the characteristic exponent give continuity for positive thresholds.

## Deviations

Threshold zero is included when the first moment is finite. At and
below two the zero event is handled by the separate contact theorem.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s a b u x : ℝ}

def tilt (u x : ℝ) := x * exp (-(u * x))
def difference (s u x : ℝ) := centre s x - tilt u x
def drift (s u : ℝ) := (∫ x in Ioi 0, density s (difference s u) x) / Z (s, 0)

def Window (s a b u : ℝ) : Prop := 0 ≤ a ∧ a ≤ u ∧ u ≤ b ∧ (2 < s ∨ 0 < a)

theorem Window.nonneg (h : Window s a b u) : 0 ≤ u := h.1.trans h.2.1

theorem tilt_bounds (hu : 0 ≤ u) (hx : 0 < x) :
    0 ≤ tilt u x ∧ tilt u x ≤ x ∧ x - tilt u x ≤ u * x ^ 2 := by
  unfold tilt
  refine ⟨by positivity, mul_le_of_le_one_right hx.le
    (exp_le_one_iff.mpr (neg_nonpos.mpr (mul_nonneg hu hx.le))), ?_⟩
  nlinarith [mul_le_mul_of_nonneg_left (add_one_le_exp (-(u*x))) hx.le]

theorem tilt_power (h : Window s a b u) (hx : 0 < x) :
    tilt u x ≤ (1 + a⁻¹) * x ^ power s := by
  have ha := inv_nonneg.mpr h.1
  unfold power
  split
  · rw [rpow_one]
    exact (tilt_bounds h.nonneg hx).2.1.trans (by nlinarith)
  next hh =>
    rw [rpow_zero,mul_one]
    have hp := h.2.2.2.resolve_left hh
    have h₁ := damped_le (mul_nonneg h.nonneg hx.le)
    have h₂ := mul_le_mul_of_nonneg_right h.2.1 (tilt_bounds h.nonneg hx).1
    rw [tilt,← mul_assoc] at h₂
    rw [tilt]
    exact (show x * exp (-(u*x)) ≤ a⁻¹ from by
      rw [← one_div,le_div_iff₀ hp]
      nlinarith).trans (by linarith)

theorem difference_cont (s : ℝ) :
    Continuous (fun p : ℝ × ℝ ↦ difference s p.1 p.2) := by
  have := centre_cont s
  unfold difference tilt
  fun_prop

theorem diff_test (hs : 1 < s) (hu : s < 3) (h : Window s a b u) :
    Test s (power s) (2 + a⁻¹ + b) (difference s u) := by
  have ha := inv_nonneg.mpr h.1
  have hb := h.nonneg.trans h.2.2.1
  refine ⟨hu,power_lt hs,by positivity,
    (difference_cont s).comp (continuous_const.prodMk continuous_id),?_,?_⟩
  · intro x hx
    obtain ⟨_,h₁,h₂⟩ := centre_le s hx.le
    obtain ⟨_,h₃,h₄⟩ := tilt_bounds h.nonneg hx
    rw [Real.norm_eq_abs,difference,abs_sub_le_iff]
    constructor <;> linarith [mul_le_mul_of_nonneg_right h.2.2.1 (sq_nonneg x),
      mul_nonneg ha (sq_nonneg x),mul_nonneg hb (sq_nonneg x),sq_nonneg x]
  intro x hx
  have hp := rpow_pos_of_pos hx (power s)
  have hc := centre_power s hx
  have ht := tilt_power h hx
  rw [Real.norm_eq_abs,difference,abs_sub_le_iff]
  constructor <;> linarith [mul_nonneg ha hp.le,mul_nonneg hb hp.le,
    (centre_le s hx.le).1,(tilt_bounds h.nonneg hx).1]

theorem drift_cont (hs : 1 < s) (hu : s < 3) : ContinuousOn (drift s) (Ioi 0) := by
  intro t ht
  have hp : 0 < t := ht
  have h : ∀ᶠ u in 𝓝 t, Window s (t / 2) (t + 1) u := by
    filter_upwards [Icc_mem_nhds (show t/2 < t by linarith) (show t < t+1 by linarith)] with u h
    exact ⟨by positivity,h.1,h.2,Or.inr (by positivity)⟩
  apply ContinuousAt.continuousWithinAt
  unfold drift
  apply ContinuousAt.div_const
  apply tendsto_integral_filter_of_dominated_convergence _
    (h.mono (fun u hh ↦ (diff_test hs hu hh).integrable.aestronglyMeasurable)) _
      (diff_test hs hu h.self_of_nhds).env
  · refine ae_of_all _ fun x ↦ ?_
    exact ((difference_cont s).comp
      (continuous_id.prodMk (continuous_const (y := x)))).continuousAt |>.const_smul (x ^ (-s))
  filter_upwards [h] with u hh
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact (diff_test hs hu hh).bound hx le_rfl

theorem drift_zero (hs : 2 < s) : drift s 0 = 0 := by
  simp [drift,density,difference,centre,hs,tilt]

end
end Asymptotics.Powbend.Stable
end
