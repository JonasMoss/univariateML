module

public import UnivariateML.Family.DigammaBounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Log gamma differences from digamma bounds

Bracketing the derivative of log gamma and comparing primitives leaves
no unknown integration constant in the difference.

## Deviations

Only positive, ordered arguments are covered.
-/

@[expose] public section
namespace UnivariateML.GammaPrimitive
open Set Real Gamma.Bounds

def main {K : Type} [Field K] (x l : K) : K :=
  (x - 1/2)*l - x + 1/(12*x) - 1/(360*x^3) + 1/(1260*x^5) - 1/(1680*x^7) + 1/(1188*x^9)

def extra {K : Type} [Field K] (x : K) : K := 691/(360360*x^11)

private theorem main_deriv {x : ℝ} (hx : 0 < x) :
    HasDerivAt (fun t ↦ main t (log t)) (log x - upper x⁻¹) x := by
  have h := hasDerivAt_id' x
  have c := hasDerivAt_const x (1 : ℝ)
  have a := ((h.sub_const (1/2)).mul (hasDerivAt_log hx.ne')).sub h
  have b := (a.add (c.div (h.const_mul 12) (by positivity))).sub
    (c.div ((h.fun_pow 3).const_mul 360) (by positivity))
  have d := (b.add (c.div ((h.fun_pow 5).const_mul 1260) (by positivity))).sub
    (c.div ((h.fun_pow 7).const_mul 1680) (by positivity))
  convert d.add (c.div ((h.fun_pow 9).const_mul 1188) (by positivity)) using 1
  · rfl
  unfold upper
  field_simp
  ring

private theorem refined_deriv {x : ℝ} (hx : 0 < x) :
    HasDerivAt (fun t ↦ main t (log t) - extra t) (log x - lower x⁻¹) x := by
  have e := (hasDerivAt_const x (691 : ℝ)).div
    (((hasDerivAt_id' x).fun_pow 11).const_mul 360360) (by positivity)
  convert (main_deriv hx).sub e using 1
  · rfl
  unfold lower
  field_simp
  ring

private theorem monotone {f g : ℝ → ℝ}
    (hd : ∀ t > 0, HasDerivAt f (g t) t) (hg : ∀ t > 0, 0 ≤ g t) :
    MonotoneOn f (Ioi 0) := by
  apply monotoneOn_of_deriv_nonneg (convex_Ioi 0)
    (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
    (fun t ht ↦ (hd t (interior_subset ht)).differentiableAt.differentiableWithinAt)
  intro t ht
  rw [(hd t (interior_subset ht)).deriv]
  exact hg t (interior_subset ht)

/-- Integrated digamma inequalities at ordered positive arguments. -/
theorem bounds {x y : ℝ} (hx : 0 < x) (h : x ≤ y) :
    main y (log y) - main x (log x) ≤ log (Real.Gamma y) - log (Real.Gamma x) ∧
    log (Real.Gamma y) - log (Real.Gamma x) ≤
      (main y (log y) - extra y) - (main x (log x) - extra x) := by
  have hy := hx.trans_le h
  constructor
  · have m := monotone
      (g := fun t ↦ Gamma.digamma t - (log t - upper t⁻¹))
      (fun t ht ↦ (Gamma.hasDerivAt_logGamma ht).sub (main_deriv ht)) (by
        intro t ht
        have gap := (gap_bounds ht).2
        unfold Gamma.scoreGap at gap
        linarith)
    have le := m hx hy h
    change log (Real.Gamma x) - main x (log x) ≤ log (Real.Gamma y) - main y (log y) at le
    linarith
  · have m := monotone
      (g := fun t ↦ log t - lower t⁻¹ - Gamma.digamma t)
      (fun t ht ↦ (refined_deriv ht).sub (Gamma.hasDerivAt_logGamma ht)) (by
        intro t ht
        have gap := (gap_bounds ht).1
        unfold Gamma.scoreGap at gap
        linarith)
    have le := m hx hy h
    change main x (log x) - extra x - log (Real.Gamma x) ≤
      main y (log y) - extra y - log (Real.Gamma y) at le
    linarith

end UnivariateML.GammaPrimitive
