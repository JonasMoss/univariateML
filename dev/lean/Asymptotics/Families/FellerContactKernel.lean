module

public import Asymptotics.Families.FellerContactBasic
public import Asymptotics.Families.ParetoClanContact
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Feller–Pareto log likelihood on the closed excess axis

The continuous extension is strictly decreasing in the excess, including at zero.
Its exponential agrees with the inclusive physical density at every feasible trial.

## Deviations

The upper shape or scale is free. Identification with the physical density requires
unit lower power. The continuity and order arguments only use positivity.
-/

public section

open Set Real

namespace Asymptotics.FellerContact

variable {p : GB2.Parameter} {i : Fin 4}

private theorem trial_pos (hp : p ∈ GB2.domain) (hi : i = 2 ∨ i = 3) {t : ℝ}
    (ht : 0 < t) (j : Fin 4) : 0 < Function.update (fun k ↦ p k) i t j := by
  rcases hi with rfl | rfl <;> fin_cases j <;>
    norm_num [Function.update, ht] <;>
    first | exact hp.1 | exact hp.2.1 | exact hp.2.2.1 | exact hp.2.2.2

private theorem trial_power (ha : p 0 * p 1 = 1) (hi : i = 2 ∨ i = 3) (t : ℝ) :
    let b := Function.update (fun k ↦ p k) i t
    b 1 * b 0 = 1 := by
  rcases hi with rfl | rfl <;> norm_num [Function.update, mul_comm (p 1), ha]

theorem ell_continuous (hp : p ∈ GB2.domain) (hi : i = 2 ∨ i = 3) :
    ContinuousOn (Function.uncurry (ell p i)) (Ici 0 ×ˢ Ioi 0) := by
  let D : Set (ℝ × ℝ) := Ici 0 ×ˢ Ioi 0
  let b (u : ℝ × ℝ) := Function.update (fun j ↦ p j) i u.2
  have hpos (u) (hu : u ∈ D) (j) : 0 < b u j := trial_pos hp hi hu.2 j
  have hc (j : Fin 4) : Continuous (fun u ↦ b u j) := by
    by_cases hj : j = i
    · subst j
      simp only [b, Function.update_self]
      exact continuous_snd
    · simp only [b, Function.update_of_ne hj]
      exact continuous_const
  have hb : ContinuousOn (fun u ↦ UnivariateML.Beta.logBeta (b u 1, b u 2)) D := by
    have h : Continuous (fun u ↦ (WithLp.toLp 2 (b u) : GB2.Parameter)) :=
      (PiLp.continuous_toLp 2 _).comp (continuous_pi hc)
    exact GB2.continuousOn_logBeta.comp h.continuousOn
      (fun u hu ↦ ⟨hpos u hu 0, hpos u hu 1, hpos u hu 2, hpos u hu 3⟩)
  have hl (j) : ContinuousOn (fun u ↦ log (b u j)) D :=
    (hc j).continuousOn.log (fun u hu ↦ (hpos u hu j).ne')
  have hr : ContinuousOn (fun u ↦ (u.1 / b u 3) ^ b u 0) D :=
    (continuous_fst.continuousOn.div (hc 3).continuousOn
      (fun u hu ↦ (hpos u hu 3).ne')).rpow (hc 0).continuousOn
        (fun u hu ↦ Or.inr (hpos u hu 0))
  have hk : ContinuousOn (fun u ↦ log (1 + (u.1 / b u 3) ^ b u 0)) D :=
    (continuousOn_const.add hr).log (fun u hu ↦
      (add_pos_of_pos_of_nonneg one_pos (rpow_nonneg (div_nonneg hu.1 (hpos u hu 3).le) _)).ne')
  exact (((hl 0).sub hb).sub (hl 3)).sub (((hc 1).add (hc 2)).continuousOn.mul hk)

theorem ell_decreasing (hp : p ∈ GB2.domain) (hi : i = 2 ∨ i = 3) :
    ∀ t ∈ Ioi 0, StrictAntiOn (fun y ↦ ell p i y t) (Ici 0) := by
  intro t ht x hx y _ hxy
  let b := Function.update (fun j ↦ p j) i t
  have hb (j) : 0 < b j := trial_pos hp hi ht j
  have hx' : 0 ≤ x / b 3 := div_nonneg hx (hb 3).le
  apply sub_lt_sub_left
  apply mul_lt_mul_of_pos_left _ (add_pos (hb 1) (hb 2))
  apply log_lt_log (add_pos_of_pos_of_nonneg one_pos (rpow_nonneg hx' (b 0)))
  exact add_lt_add_right (rpow_lt_rpow hx' (div_lt_div_of_pos_right hxy (hb 3)) (hb 0)) _

theorem ell_log (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1) (hi : i = 2 ∨ i = 3)
    {y t : ℝ} (hy : 0 < y) (ht : 0 < t) :
    ell p i y t = GB2.logDensity (log y)
      (WithLp.toLp 2 (Function.update (fun j ↦ p j) i t)) - log y := by
  let b := Function.update (fun j ↦ p j) i t
  have hs : 0 < b 3 := trial_pos hp hi ht 3
  have hpow : exp (b 0 * (log y - log (b 3))) = (y / b 3) ^ b 0 := by
    rw [rpow_def_of_pos (div_pos hy hs), log_div hy.ne' hs.ne', mul_comm]
  have hab : b 1 * b 0 = 1 := trial_power ha hi t
  change ell p i y t = GB2LogLaw.logDensity (log (b 3)) (b 0) (b 1) (b 2) (log y) - log y
  rw [GB2LogLaw.logDensity_eq, hpow, ← mul_assoc (b 1) (b 0), hab]
  dsimp only [ell, b]
  ring

theorem ell_contact (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1) (hi : i = 2 ∨ i = 3)
    {v x t : ℝ} (hx : v ≤ x) (ht : 0 < t) :
    let b := Function.update (fun j ↦ p j) i t
    ParetoClanContact.contactDensity v (b 3) (b 0) (b 1) (b 2) x = exp (ell p i (x-v) t) := by
  rcases hx.eq_or_lt with rfl | h
  · simp [ParetoClanContact.contactDensity, ParetoClanEdge.coefficient, ell,
      zero_rpow (trial_pos hp hi ht 0).ne', trial_power ha hi t]
  · dsimp only
    rw [ParetoClanContact.contactDensity, ite_eq_right h.ne',
      ParetoClanMoving.density, ite_eq_left h,
      ell_log hp ha hi (sub_pos.mpr h) ht]
    rfl

end Asymptotics.FellerContact

end
