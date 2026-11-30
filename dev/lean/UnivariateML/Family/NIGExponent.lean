module

public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.Calculus.Deriv.Inv
public import Mathlib.Analysis.SpecialFunctions.Sqrt
public import Mathlib.Analysis.SpecialFunctions.Trigonometric.Arctan

import Mathlib.Tactic

set_option linter.style.header false

/-! Deterministic NIG exponent and its curvature bound. -/

@[expose] public section

namespace UnivariateML.NIGExponent

open Real Set

noncomputable section

def q (δ y : ℝ) : ℝ := √(δ^2+y^2)

def exponent (α β δ y : ℝ) : ℝ :=
  α*q δ y-β*y-δ*√(α^2-β^2)

private theorem qpos {δ : ℝ} (hd : 0 < δ) (y : ℝ) : 0 < q δ y := by
  unfold q
  positivity

theorem exponent_angle {α β δ : ℝ} (hd : 0 < δ) (hβ : |β| < α) (y : ℝ) :
    let γ := √(α^2-β^2)
    let θ := arctan (y/δ)-arctan (β/γ)
    exponent α β δ y = α*q δ y*(1-cos θ) := by
  dsimp only
  let γ := √(α^2-β^2)
  have ha := (abs_nonneg β).trans_lt hβ
  have hp : 0 < α^2-β^2 := by
    have h := pow_lt_pow_left₀ hβ (abs_nonneg β) (by decide : 2 ≠ 0)
    simpa [sq_abs, sub_pos] using h
  have hg : 0 < γ := sqrt_pos.2 hp
  have hgs : γ^2 = α^2-β^2 := sq_sqrt hp.le
  have hy : √(1+(y/δ)^2) = q δ y/δ := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos (qpos hd _) hd)).2
    have hs : (q δ y)^2 = δ^2+y^2 := sq_sqrt (by positivity)
    field_simp [hd.ne']
    linarith
  have hb : √(1+(β/γ)^2) = α/γ := by
    apply (sqrt_eq_iff_mul_self_eq_of_pos (div_pos ha hg)).2
    field_simp [hg.ne']
    linarith
  change exponent α β δ y = α*q δ y*(1-cos (arctan (y/δ)-arctan (β/γ)))
  rw [cos_sub, cos_arctan, cos_arctan, sin_arctan, sin_arctan, hy, hb]
  change α*q δ y-β*y-δ*γ = _
  field_simp [hd.ne', hg.ne', ha.ne', (qpos hd y).ne']
  ring

private theorem q_deriv {δ : ℝ} (hd : 0 < δ) (y : ℝ) :
    HasDerivAt (q δ) (y/q δ y) y := by
  have h := (((hasDerivAt_id y).pow 2).const_add (δ^2)).sqrt
    (by positivity : δ^2+y^2 ≠ 0)
  have he : y/q δ y = (2:ℝ)*y/(2*q δ y) := by ring
  rw [he]
  unfold q
  simpa only [q, id_eq, Pi.pow_apply, Nat.cast_ofNat, Nat.reduceSub, pow_one, mul_one] using h

private theorem ratio_deriv {δ : ℝ} (hd : 0 < δ) (y : ℝ) :
    HasDerivAt (fun x ↦ x/q δ x) (δ^2/(q δ y)^3) y := by
  have h := (hasDerivAt_id y).div (q_deriv hd y) (qpos hd y).ne'
  convert h using 1
  · rfl
  · simp only [id_eq, one_mul]
    have hs : (q δ y)^2 = δ^2+y^2 := sq_sqrt (by positivity)
    field_simp [(qpos hd y).ne']
    linear_combination -hs

theorem exponent_midpoint {α β δ k a b : ℝ} (hd : 0 < δ) (hab : a ≤ b)
    (hk : ∀ x ∈ Icc a b, k ≤ α*δ^2/(q δ x)^3) :
    k*(b-a)^2/4 ≤ exponent α β δ a + exponent α β δ b -
      2*exponent α β δ ((a+b)/2) := by
  let f x := exponent α β δ x-k*x^2/2
  let g x := α*(x/q δ x)-β-k*x
  have hfg (x : ℝ) : HasDerivAt f (g x) x := by
    have h := ((((q_deriv hd x).const_mul α).sub
      ((hasDerivAt_id x).const_mul β)).sub_const (δ*√(α^2-β^2))).sub
      ((((hasDerivAt_id x).pow 2).const_mul k).div_const 2)
    convert h using 1
    · funext u
      simp [f, exponent]
    · simp [g]
      ring
  have hgg (x : ℝ) : HasDerivAt g (α*δ^2/(q δ x)^3-k) x := by
    have h := (((ratio_deriv hd x).const_mul α).sub_const β).sub
      ((hasDerivAt_id x).const_mul k)
    convert h using 1
    · rfl
    · ring
  have he : deriv f = g := funext fun x ↦ (hfg x).deriv
  have hc : ConvexOn ℝ (Icc a b) f := by
    apply convexOn_of_deriv2_nonneg (convex_Icc _ _)
      (fun x _ ↦ (hfg x).continuousAt.continuousWithinAt)
      (fun x _ ↦ (hfg x).differentiableAt.differentiableWithinAt)
    · rw [he]
      exact fun x _ ↦ (hgg x).differentiableAt.differentiableWithinAt
    · intro x hx
      change 0 ≤ deriv (deriv f) x
      rw [he, (hgg x).deriv]
      exact sub_nonneg.mpr (hk x (interior_subset hx))
  have hh := hc.2 (left_mem_Icc.mpr hab) (right_mem_Icc.mpr hab)
    (show (0:ℝ) ≤ 1/2 by norm_num) (show (0:ℝ) ≤ 1/2 by norm_num)
    (show (1:ℝ)/2+1/2 = 1 by norm_num)
  simp only [smul_eq_mul] at hh
  rw [show (1:ℝ)/2*a + 1/2*b = (a+b)/2 by ring] at hh
  dsimp [f] at hh
  have heq : k*(b-a)^2/4 =
      k*a^2/2+k*b^2/2-k*((a+b)/2)^2 := by ring
  rw [heq]
  linarith only [hh]

theorem exponent_nonneg {α β δ : ℝ} (hd : 0 < δ) (hβ : |β| < α) (y : ℝ) :
    0 ≤ exponent α β δ y := by
  rw [exponent_angle hd hβ]
  exact mul_nonneg (mul_nonneg ((abs_nonneg _).trans hβ.le) (qpos hd y).le)
    (sub_nonneg.mpr (cos_le_one _))

end
end UnivariateML.NIGExponent
end
