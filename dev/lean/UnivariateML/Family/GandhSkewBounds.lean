module

public import UnivariateML.Family.GandhTail
public import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounds with both Tukey shapes varying

A positive lower bound on a single likelihood away from the median
bounds both shapes at fixed scale. First control the product h z²
by the Gaussian penalty and the tail part of the Jacobian. Then use
the exact equation for g times the residual to control the skew.

## Deviations

These are level bounds for a single observation. The scale must be
positive and the observation must have a finite latent coordinate.
-/

@[expose] public section

namespace UnivariateML.GandhSkew

open Real GQuantile Gandh GandhTail Set Filter Topology

noncomputable section

variable {μ σ g h z x d c b : ℝ}

theorem dslope_eq (g z : ℝ) : base g z = z * dslope exp 0 (g*z) := by
  by_cases hg : g = 0
  · simp [base,hg,dslope_same,Real.deriv_exp]
  by_cases hz : z = 0
  · simp [hz,base]
  rw [dslope_of_ne _ (mul_ne_zero hg hz),slope_def_field,sub_zero,exp_zero,
    base,ite_eq_right hg]
  field_simp

theorem base_cont : Continuous (fun p : ℝ × ℝ ↦ base p.1 p.2) := by
  have hc : Continuous (dslope exp 0) := by
    refine continuous_iff_continuousAt.mpr fun x ↦ ?_
    rcases eq_or_ne x 0 with rfl|hne
    · exact continuousAt_dslope_same.mpr (differentiableAt_exp)
    · exact (continuousAt_dslope_of_ne hne).mpr continuous_exp.continuousAt
  simp_rw [dslope_eq]
  exact continuous_snd.mul (hc.comp (continuous_fst.mul continuous_snd))

theorem skew_identity (hx : forward (shape g) μ σ h z = x) :
    σ * exp (h * (shape g).L z) * exp (g*z) =
    σ * exp (h * (shape g).L z) + g * (x - μ) := by
  have he : exp (g*z) = 1 + g * (shape g).B z := by
    change exp (g*z) = 1 + g * base g z
    by_cases hg : g = 0
    · simp [hg]
    rw [base,ite_eq_right hg,mul_div_cancel₀ _ hg]
    ring
  rw [he,← hx,forward,add_sub_cancel_left]
  ring

theorem weighted_jac (hs : 0 < σ) (hh : 0 ≤ h) (hb : b ≤ score (shape g) σ h z) :
    jac (shape g) σ h z * |z| ≤ exp (-b) := by
  have hj := (regular g).positive hs hh z
  have hz : |z| ≤ exp (z^2/2) := by
    linarith [add_one_le_exp (z^2/2),sq_nonneg (|z|-1),sq_abs z]
  refine (mul_le_mul_of_nonneg_left hz hj.le).trans ?_
  rw [← log_le_iff_le_exp (by positivity),log_mul hj.ne' (exp_pos _).ne',log_exp]
  unfold score at hb
  linarith

theorem exp_bound (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) (hb : b ≤ score (shape g) σ h z) :
    exp (h * (shape g).L z) ≤ exp (exp (-b) / (2*d)) := by
  have hl := (mul_le_mul_of_nonneg_right (tail_part hs hx) (abs_nonneg z)).trans
    (weighted_jac hs hh hb)
  rw [mul_assoc _ |z|,← sq,sq_abs] at hl
  rw [exp_le_exp,le_div_iff₀ (by positivity)]
  change h * (z^2/2) * _ ≤ _
  linarith [mul_le_mul_of_nonneg_left hx' (show 0 ≤ h * z^2 by positivity)]

theorem skew_bound (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) (hb : b ≤ score (shape g) σ h z) :
    |g| ≤ (exp (-b) + σ * exp (exp (-b) / (2*d))) / d := by
  have hf := (jac_floor g z hs hh).trans (jac_ceiling hs hh hb)
  have hp : 0 < σ * exp (h * (shape g).L z) * exp (g*z) := by positivity
  rw [skew_identity hx] at hf hp
  rw [le_div_iff₀ hd]
  refine (mul_le_mul_of_nonneg_left hx' (abs_nonneg g)).trans ?_
  rw [← abs_mul,abs_le]
  have he := mul_le_mul_of_nonneg_left (exp_bound hs hh hx hd hx' hb) hs.le
  constructor <;> linarith [exp_pos (-b),mul_pos hs (exp_pos (h * (shape g).L z))]

def G (σ d b : ℝ) := (exp (-b) + σ * exp (exp (-b) / (2*d))) / d

def Z (σ d b : ℝ) := -log σ + (G σ d b + 1)^2/2 - b

def H (σ d b : ℝ) := exp (2*G σ d b * Z σ d b) * exp (-b)^2 / d^2

theorem pair_bound (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) (hb : b ≤ score (shape g) σ h z) :
    |g| ≤ G σ d b ∧ h ≤ H σ d b := by
  have hg : |g| ≤ G σ d b := skew_bound hs hh hx hd hx' hb
  have hz : |z| ≤ Z σ d b := by
    have hp : (|g| + 1)^2 ≤ (G σ d b + 1)^2 := by gcongr
    unfold Z
    linarith [score_scale hs hh hs le_rfl g z]
  refine ⟨hg,?_⟩
  unfold H
  rw [le_div_iff₀ (by positivity)]
  refine (tail_bound hs hh hx hd hx').trans ?_
  have hp := (regular g).positive hs hh z
  have hg' := (abs_nonneg _).trans hg
  have hm := jac_ceiling hs hh hb
  gcongr

theorem score_ceiling (hs : 0 < σ) (hh : 0 ≤ h) (hx : forward (shape g) μ σ h z = x)
    (hd : 0 < d) (hx' : d ≤ |x - μ|) :
    score (shape g) σ h z ≤ max 0 (-log σ + (G σ d 0 + 1)^2/2) := by
  rcases le_total (score (shape g) σ h z) 0 with hl|hl
  · exact hl.trans (le_max_left _ _)
  have hg := (pair_bound hs hh hx hd hx' hl).1
  have hp : (|g| + 1)^2 ≤ (G σ d 0 + 1)^2 := by gcongr
  exact le_trans (by linarith [score_scale hs hh hs le_rfl g z,abs_nonneg z]) (le_max_right _ _)

end
end UnivariateML.GandhSkew
end
