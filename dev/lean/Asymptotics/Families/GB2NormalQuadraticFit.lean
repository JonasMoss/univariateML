module

public import Asymptotics.Families.GB2NormalQuadratic

set_option linter.style.header false

/-! # Projection and exact selection for the GB2 quadratic experiment

Completing squares bounds errors in all four coordinates, including the
signed skew coordinate on the two log gamma faces. To decide whether the
height vanishes exactly under a perturbation, move to height zero at fixed
adjusted scale. This comparison only requires a remainder proportional to
the height of the trial.

## Deviations

The perturbation bounds concern twice the log likelihood ratio. They are
hypotheses here. There is no assertion of likelihood localization.
-/

@[expose] public section

namespace Asymptotics.GB2NormalQuadratic
open EMGNormalMoments

theorem gap (z : V) (u v x h : ℝ) :
    objective z (fit z) - objective z (u,v,x,h) =
      (u+x-z 0)^2 + 2*(v+h/2-z 1/2)^2 +
        2*(x-signed z)^2/3 + (h-height z)^2/6 + 30*h*max (z 3) 0 := by
  rw [objective_fit]
  simp only [fullGain, gain, objective, linear, signed, height]
  rcases le_total (z 3) 0 with hz|hz
  · rw [max_eq_right hz, max_eq_left (show 0 ≤ -90*z 3 by linarith)]
    ring
  · rw [max_eq_left hz, max_eq_right (show -90*z 3 ≤ 0 by linarith)]
    ring

/-- A separation bound in the original coordinates of the mode chart. -/
theorem separation (z : V) (u v x h : ℝ) (hh : 0 ≤ h) :
    (u - (z 0 - signed z))^2 + (v - (z 1/2 - height z/2))^2 +
      (x - signed z)^2 + (h - height z)^2 ≤
      9 * (objective z (fit z) - objective z (u,v,x,h)) := by
  rw [gap]
  have hp := mul_nonneg hh (le_max_right (z 3) 0)
  linarith only [hp, sq_nonneg (u+x-z 0 + (x-signed z)),
    sq_nonneg (v+h/2-z 1/2 + (h-height z)/2),
    sq_nonneg (u+x-z 0), sq_nonneg (v+h/2-z 1/2), sq_nonneg (x-signed z)]

/-- The unique optimizer of the quadratic over the entire closed half-space. -/
theorem unique (z : V) (a : Chart) (ha : 0 ≤ a.2.2.2) :
    objective z (fit z) ≤ objective z a ↔ a = fit z := by
  obtain ⟨u,v,x,h⟩ := a
  refine ⟨fun he ↦ ?_, fun e ↦ by rw [e]⟩
  have hs := separation z u v x h ha
  have hu := sq_nonneg (u - (z 0 - signed z))
  have hv := sq_nonneg (v - (z 1/2 - height z/2))
  have hx := sq_nonneg (x - signed z)
  have hh := sq_nonneg (h - height z)
  simp only [fit, Prod.mk.injEq]
  refine ⟨?_, ?_, ?_, ?_⟩ <;>
    apply sub_eq_zero.mp <;> apply sq_eq_zero_iff.mp <;> linarith only [he, hs, hu, hv, hx, hh]

theorem isMaxOn (z : V) :
    IsMaxOn (objective z) {a : Chart | 0 ≤ a.2.2.2} (fit z) := by
  intro a ha
  exact le_of_not_gt fun he ↦ (ne_of_gt he)
    (congrArg (objective z) ((unique z a ha).mp he.le))

noncomputable def normalFit (z : V) : Chart := (z 0, z 1/2, 0, 0)

theorem normal_max (z : V) (u v : ℝ) :
    objective z (u,v,0,0) ≤ objective z (normalFit z) := by
  simp only [normalFit, objective, linear]
  linarith only [sq_nonneg (u-z 0), sq_nonneg (v-z 1/2)]

theorem gain_eq (z : V) :
    objective z (fit z) - objective z (normalFit z) = gain z := by
  rw [objective_fit]
  simp only [fullGain, normalFit, objective, linear]
  ring

/-- Profit from moving to the gamma boundary while holding the adjusted
nuisance coordinates and signed shape fixed. -/
theorem retract (z : V) (u v x h : ℝ) :
    objective z (u,v+h/2,x,0) - objective z (u,v,x,h) = h*(h/6 + 30*z 3) := by
  simp only [objective, linear]
  ring

/-- Comparisons needed at a maximizing trial. The full value error is
bounded by `ε`, and the error of the difference to the face by `δ * h`. -/
structure Comparison (z : V) (L : Chart → ℝ) (u v x h ε δ : ℝ) : Prop where
  feasible : 0 ≤ h
  vsFit : L (fit z) ≤ L (u,v,x,h)
  vsFace : L (u,v+h/2,x,0) ≤ L (u,v,x,h)
  fitError : |L (fit z) - objective z (fit z)| ≤ ε
  trialError : |L (u,v,x,h) - objective z (u,v,x,h)| ≤ ε
  faceError : objective z (u,v+h/2,x,0) - objective z (u,v,x,h) ≤
    L (u,v+h/2,x,0) - L (u,v,x,h) + δ*h

namespace Comparison

variable {z : V} {L : Chart → ℝ} {u v x h ε δ : ℝ}
  (c : Comparison z L u v x h ε δ)
include c

theorem near : objective z (fit z) - objective z (u,v,x,h) ≤ 2*ε := by
  linarith only [c.vsFit, (abs_le.mp c.fitError).1, (abs_le.mp c.trialError).2]

theorem close :
    (u - (z 0 - signed z))^2 + (v - (z 1/2 - height z/2))^2 +
      (x - signed z)^2 + (h - height z)^2 ≤ 18*ε :=
  (separation z u v x h c.feasible).trans (by linarith only [c.near])

theorem value : |L (u,v,x,h) - fullGain z| ≤ ε := by
  rw [← objective_fit]
  have hm : objective z (u,v,x,h) ≤ objective z (fit z) :=
    isMaxOn z (show (u,v,x,h) ∈ {a : Chart | 0 ≤ a.2.2.2} from c.feasible)
  exact abs_le.mpr ⟨by linarith only [c.vsFit, (abs_le.mp c.fitError).1],
    by linarith only [hm, (abs_le.mp c.trialError).2]⟩

/-- An error bound for the fitted lognormal value suffices to compare gains. -/
theorem relative {b η : ℝ} (hb : |b - objective z (normalFit z)| ≤ η) :
    |L (u,v,x,h) - b - gain z| ≤ ε + η := by
  rw [← gain_eq, objective_fit]
  rw [show L (u,v,x,h) - b - (fullGain z - objective z (normalFit z)) =
    L (u,v,x,h) - fullGain z - (b - objective z (normalFit z)) by ring]
  exact (abs_sub _ _).trans (add_le_add c.value hb)

/-- The sign of skew separates the two orientations on the boundary. -/
theorem orientation (hs : 18 * ε < (signed z) ^ 2) :
    (0 < x ↔ 0 < z 2) ∧ (x < 0 ↔ z 2 < 0) := by
  have hx : (x-signed z)^2 < (signed z)^2 := by
    linarith only [c.close, hs, sq_nonneg (u - (z 0 - signed z)),
      sq_nonneg (v - (z 1/2 - height z/2)), sq_nonneg (h - height z)]
  have hp : 0 < x * z 2 := by
    unfold signed at hx
    linarith only [hx, sq_nonneg x]
  rcases mul_pos_iff.mp hp with ⟨h₁,h₂⟩|⟨h₁,h₂⟩
  · simp [h₁, h₂, not_lt.mpr h₁.le, not_lt.mpr h₂.le]
  · simp [h₁, h₂, not_lt.mpr h₁.le, not_lt.mpr h₂.le]

/-- The decision uses the convolution quartic coordinate, which has
the opposite sign from the GB2 height score. -/
theorem interior (hs : 18 * ε < (90 * z 3) ^ 2) (hd : δ < 30 * |z 3|) :
    0 < h ↔ z 3 < 0 := by
  constructor
  · intro hp
    by_contra! hz
    rw [abs_of_nonneg hz] at hd
    have hf := c.faceError
    rw [retract] at hf
    have hlt : h*δ < h*(h/6 + 30*z 3) :=
      mul_lt_mul_of_pos_left (by linarith only [hp, hd]) hp
    linarith only [hlt, hf, c.vsFace]
  · intro hz
    by_contra! hn
    have he := hn.antisymm c.feasible
    have hh : (h-height z)^2 < (90*z 3)^2 := by
      linarith only [c.close, hs, sq_nonneg (u - (z 0 - signed z)),
        sq_nonneg (v - (z 1/2 - height z/2)), sq_nonneg (x - signed z)]
    rw [height, max_eq_left (show 0 ≤ -90*z 3 by linarith), he] at hh
    linarith only [hh]

end Comparison
end Asymptotics.GB2NormalQuadratic
