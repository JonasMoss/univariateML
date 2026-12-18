module

public import Asymptotics.Families.GB2EdgePhysical
public import Mathlib.Analysis.Convex.Function
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Supporting lines for the one-sided GB2 chart

For positive smoothing width the reciprocal of the slope offset is a
constant plus an exponential. Its midpoint convexity supplies a three-point
inequality which also holds for the broken line on the double Pareto axis.

## Deviations

The total width must be positive. At the kink we use the right derivative.
The hard support boundary is outside this chart.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Edge
noncomputable section

/-- Slope of a supporting line at signed distance `z` from contact. -/
def trialSlope (ρ U K z : ℝ) :=
  if 0 < U then -ρ + (1 + ρ*K) / (K + (U + K)*exp (z/U))
  else if z < 0 then K⁻¹ else -ρ

variable {ρ U K : ℝ}

private theorem smooth_deriv (hu : 0 < U) (hk : 0 ≤ K) (z : ℝ) :
    HasDerivAt (trialLog ρ U K) (trialSlope ρ U K z) z := by
  have hd := ((hasDerivAt_const z (log ρ + correction ρ U K)).sub
    ((hasDerivAt_id' z).const_mul ρ)).sub ((penalty_deriv hu hk z).const_mul (1+ρ*K))
  convert hd using 1
  · ext t; rfl
  simp only [trialSlope, ite_eq_left hu, div_eq_mul_inv, mul_one, zero_sub, mul_neg, sub_neg_eq_add]

private theorem smooth_support (hr : 0 < ρ) (hu : 0 < U) (hk : 0 ≤ K) (x y : ℝ) :
    trialLog ρ U K y ≤ trialLog ρ U K x + trialSlope ρ U K x * (y-x) := by
  have ha : Antitone (trialSlope ρ U K) := by
    intro u v huv
    simp only [trialSlope, ite_eq_left hu]
    exact add_le_add le_rfl (div_le_div_of_nonneg_left (by positivity) (by positivity)
      (add_le_add le_rfl (mul_le_mul_of_nonneg_left (exp_le_exp.mpr
        (div_le_div_of_nonneg_right huv hu.le)) (by positivity))))
  have hc : Continuous (trialLog ρ U K) := continuous_iff_continuousAt.mpr
    fun z ↦ (smooth_deriv hu hk z).continuousAt
  rcases lt_trichotomy x y with h|h|h
  · obtain ⟨u,hu',he⟩ := exists_hasDerivAt_eq_slope _ (trialSlope ρ U K) h hc.continuousOn
      (fun z _ ↦ smooth_deriv hu hk z)
    have hl := (div_le_iff₀ (sub_pos.mpr h)).mp (he.ge.trans (ha hu'.1.le))
    linarith
  · simp [h]
  · obtain ⟨u,hu',he⟩ := exists_hasDerivAt_eq_slope _ (trialSlope ρ U K) h hc.continuousOn
      (fun z _ ↦ smooth_deriv hu hk z)
    have hl := (le_div_iff₀ (sub_pos.mpr h)).mp ((ha hu'.2.le).trans he.le)
    linarith

theorem trialLog_super (hr : 0 < ρ) (hu : 0 ≤ U) (hk : 0 ≤ K) (h : 0 < U + K)
    (c x y : ℝ) : trialLog ρ U K (y-c) ≤
      trialLog ρ U K (x-c) + trialSlope ρ U K (x-c) * (y-x) := by
  rcases hu.eq_or_lt with h0|hu
  · subst U
    rw [zero_add] at h
    simp only [trialLog, trialSlope, penalty, lt_self_iff_false, ite_false]
    split
    · next hx =>
        rw [max_eq_left (by linarith : 0 ≤ -(x-c))]
        have hv := mul_le_mul_of_nonneg_left
          (div_le_div_of_nonneg_right (le_max_left (-(y-c)) (0 : ℝ)) hk)
          (show 0 ≤ 1+ρ*K by positivity)
        suffices he : log ρ + correction ρ 0 K - ρ * (y-c) - (1+ρ*K)*(-(y-c)/K) =
            log ρ + correction ρ 0 K - ρ * (x-c) - (1+ρ*K)*(-(x-c)/K) + K⁻¹*(y-x) by
          rw [← he]
          exact sub_le_sub_left hv _
        field_simp
        ring
    · next hx =>
        rw [max_eq_right (by linarith : -(x-c) ≤ 0), zero_div]
        have hv : 0 ≤ (1+ρ*K)*(max (-(y-c)) 0/K) :=
          mul_nonneg (by positivity) (div_nonneg (le_max_right _ _) hk)
        linarith
  · simpa only [sub_sub_sub_cancel_right] using smooth_support hr hu hk (x-c) (y-c)

theorem trialLog_concave (hr : 0 < ρ) (hu : 0 ≤ U) (hk : 0 ≤ K) (h : 0 < U + K)
    (c : ℝ) : ConcaveOn ℝ Set.univ (fun x ↦ trialLog ρ U K (x-c)) := by
  refine ⟨convex_univ, ?_⟩
  intro x _ y _ a b ha hb hab
  simp only [smul_eq_mul]
  let z := a*x+b*y
  apply (add_le_add (mul_le_mul_of_nonneg_left (trialLog_super hr hu hk h c z x) ha)
    (mul_le_mul_of_nonneg_left (trialLog_super hr hu hk h c z y) hb)).trans
  change _ ≤ trialLog ρ U K (z-c)
  have he : a*x+b*y = z := rfl
  linear_combination (trialLog ρ U K (z-c) - trialSlope ρ U K (z-c)*z)*hab +
    trialSlope ρ U K (z-c)*he

theorem trialSlope_nonneg (hr : 0 < ρ) (_hu : 0 ≤ U) (hk : 0 ≤ K) (_h : 0 < U + K)
    (z : ℝ) : 0 ≤ trialSlope ρ U K z + ρ := by
  unfold trialSlope
  split_ifs
  · rw [neg_add_cancel_comm]
    positivity
  · positivity
  · exact (neg_add_cancel ρ).ge

theorem trialSlope_le (hr : 0 < ρ) (hu : 0 ≤ U) (hk : 0 ≤ K) (h : 0 < U + K)
    (z : ℝ) : K * trialSlope ρ U K z ≤ 1 := by
  rcases hu.eq_or_lt with h0|hu
  · subst U
    rw [zero_add] at h
    simp only [trialSlope, lt_self_iff_false, ite_false]
    split
    · exact (mul_inv_cancel₀ h.ne').le
    · linarith [mul_pos h hr]
  · rw [trialSlope, ite_eq_left hu, mul_add, ← le_sub_iff_add_le', ← mul_div_assoc,
      div_le_iff₀ (by positivity)]
    nlinarith [mul_nonneg (show 0 ≤ 1+ρ*K by positivity)
      (mul_pos h (exp_pos (z/U))).le]

theorem trialSlope_growth (hr : 0 < ρ) (_hu : 0 ≤ U) (hk : 0 ≤ K) (_h : 0 < U + K)
    (c : ℝ) (hU : 0 < U) :
    trialSlope ρ U K (-2-c) + ρ ≤ exp (3/U) * (trialSlope ρ U K (1-c) + ρ) := by
  simp only [trialSlope, ite_eq_left hU, neg_add_cancel_comm]
  rw [← mul_div_assoc, div_le_div_iff₀ (by positivity) (by positivity), mul_comm (exp _),
    mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  rw [mul_add, mul_left_comm _ (U+K), ← exp_add,
    show 3/U + (-2-c)/U = (1-c)/U by ring]
  exact add_le_add (le_mul_of_one_le_left hk (one_le_exp_iff.mpr (by positivity))) le_rfl

private theorem ratio_quad {A B C d : ℝ} (ha : 0 < A) (hb : 0 < B) (hc : 0 < C)
    (hd : 0 < d) (hm : 2 * B ≤ A + C) :
    (d/A - d/B)*(d/C) ≤ (d/B - d/C)*(d/A) := by
  field_simp
  linarith


/-- Midpoint convexity of the denominator, with the same comparison
on the piecewise linear boundary. -/
theorem trialSlope_quad (hr : 0 < ρ) (hu : 0 ≤ U) (hk : 0 ≤ K) (h : 0 < U + K)
    (c : ℝ) :
    let s := fun x ↦ trialSlope ρ U K (x-c)
    let p := s (-2) - s 1
    let q := s 1 - s 4
    let b := s 4 + ρ
    p*b ≤ q*(p+q+b) := by
  intro s p q b
  have he : p+q+b = s (-2) + ρ := by unfold p q b; ring
  rw [he]
  change (s (-2)-s 1)*(s 4 + ρ) ≤ (s 1-s 4)*(s (-2) + ρ)
  rw [← add_sub_add_right_eq_sub (s (-2)) (s 1) ρ, ← add_sub_add_right_eq_sub (s 1) (s 4) ρ]
  rcases hu.eq_or_lt with h0|hu
  · subst U
    by_cases ht : 4 < c
    · simp [s, trialSlope, ht, show 1 < c by linarith, show -2 < c by linarith]
    · have h4 : s 4 + ρ = 0 := by simp [s, trialSlope, ht]
      rw [h4, mul_zero, sub_zero]
      exact mul_nonneg (trialSlope_nonneg hr le_rfl hk h _) (trialSlope_nonneg hr le_rfl hk h _)
  simp only [s, trialSlope, ite_eq_left hu, neg_add_cancel_comm]
  apply ratio_quad (by positivity) (by positivity) (by positivity) (by positivity)
  have ht : 2 ≤ exp (-3/U) + exp (3/U) := by
    rw [neg_div]
    linarith [add_one_le_exp (-(3/U)), add_one_le_exp (3/U)]
  have hm := mul_le_mul_of_nonneg_left ht (exp_pos ((1-c)/U)).le
  rw [mul_add, ← exp_add, ← exp_add,
    show (1-c)/U + -3/U = (-2-c)/U by ring,
    show (1-c)/U + 3/U = (4-c)/U by ring] at hm
  linarith [mul_le_mul_of_nonneg_left hm h.le]

end
end Asymptotics.GB2Edge
end
