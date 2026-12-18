module

public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
import Mathlib.Analysis.SpecialFunctions.Log.Basic
import Mathlib.Analysis.Calculus.LocalExtr.Rolle
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Identifying smooth GB2 competitors from three marks

The reciprocal mark derivative is a shifted exponential. Three agreements
give two agreements of its derivative by Rolle's theorem. Taking logarithms
then identifies the exponential rate and hence both remaining parameters.

## Deviations

This is deterministic identification for positive smoothing width, including
the gamma axis. The hypotheses are equality of the three mark derivatives.
Differentiability of the optimized value at the marks is a separate step.
-/

@[expose] public section
open Real Set
namespace Asymptotics.GB2Edge

private theorem mark_slope (u k d x : ℝ) :
    HasDerivAt (fun t ↦ k + (u + k)*exp ((t-d)/u)) ((u + k)*exp ((x-d)/u)/u) x := by
  convert (((((hasDerivAt_id' x).sub_const d).div_const u).exp).const_mul (u + k)).const_add k
    using 1
  ring

/-- Three distinct marks identify both widths and the adjusted contact. -/
theorem marks_identify {u k d u' k' d' x y z : ℝ}
    (hu : 0 < u) (hu' : 0 < u') (hk : 0 ≤ k) (hk' : 0 ≤ k')
    (hxy : x < y) (hyz : y < z)
    (hx : (k + (u + k) * exp ((x - d) / u))⁻¹ = (k' + (u' + k') * exp ((x - d') / u'))⁻¹)
    (hy : (k + (u + k) * exp ((y - d) / u))⁻¹ = (k' + (u' + k') * exp ((y - d') / u'))⁻¹)
    (hz : (k + (u + k) * exp ((z - d) / u))⁻¹ = (k' + (u' + k') * exp ((z - d') / u'))⁻¹) :
    u = u' ∧ k = k' ∧ d = d' := by
  let F (t : ℝ) := (k+(u + k)*exp ((t-d)/u)) - (k'+(u'+k')*exp ((t-d')/u'))
  let G (t : ℝ) := (u + k)*exp ((t-d)/u)/u - (u'+k')*exp ((t-d')/u')/u'
  have hd (t : ℝ) : HasDerivAt F (G t) t :=
    (mark_slope u k d t).sub (mark_slope u' k' d' t)
  have hc : Continuous F := continuous_iff_continuousAt.mpr fun t ↦ (hd t).continuousAt
  have hX : F x = 0 := sub_eq_zero.mpr (inv_injective hx)
  have hY : F y = 0 := sub_eq_zero.mpr (inv_injective hy)
  have hZ : F z = 0 := sub_eq_zero.mpr (inv_injective hz)
  obtain ⟨a,ha,ha'⟩ := exists_hasDerivAt_eq_zero hxy hc.continuousOn
    (hX.trans hY.symm) (fun t _ ↦ hd t)
  obtain ⟨b,hb,hb'⟩ := exists_hasDerivAt_eq_zero hyz hc.continuousOn
    (hY.trans hZ.symm) (fun t _ ↦ hd t)
  have hlog (t : ℝ) (h : G t = 0) :
      log (u + k) + (t-d)/u - log u = log (u'+k') + (t-d')/u' - log u' := by
    unfold G at h
    have H := congrArg log (sub_eq_zero.mp h)
    rwa [log_div (by positivity) hu.ne', log_div (by positivity) hu'.ne',
      log_mul (by positivity) (exp_pos _).ne', log_mul (by positivity) (exp_pos _).ne',
      log_exp, log_exp] at H
  have he : (b-a)/u = (b-a)/u' := by
    have haL := hlog a ha'
    have hbL := hlog b hb'
    simp only [sub_div] at haL hbL ⊢
    linarith only [haL, hbL]
  have hab := (sub_pos.mpr (ha.2.trans hb.1)).ne'
  have heu : u = u' := (mul_left_cancel₀ hab ((div_eq_div_iff hu.ne' hu'.ne').mp he)).symm
  subst u'
  have heq : (u + k)*exp ((a-d)/u) = (u + k')*exp ((a-d')/u) :=
    (div_left_inj₀ hu.ne').mp (sub_eq_zero.mp ha')
  have hek : k = k' := by
    unfold F at hX
    have H' : (u + k)*exp ((x-d)/u) = (u + k')*exp ((x-d')/u) := by
      rw [show (x-d)/u = (a-d)/u + (x-a)/u by ring,
          show (x-d')/u = (a-d')/u + (x-a)/u by ring,
          exp_add, exp_add, ← mul_assoc, ← mul_assoc, heq]
    linarith only [hX, H']
  subst k'
  have het := exp_injective (mul_left_cancel₀ (show u + k ≠ 0 by positivity) heq)
  exact ⟨rfl,rfl,sub_right_injective ((div_left_inj₀ hu.ne').mp het)⟩

end Asymptotics.GB2Edge
end
