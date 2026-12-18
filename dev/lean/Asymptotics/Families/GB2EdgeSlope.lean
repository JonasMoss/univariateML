module

public import Asymptotics.Families.GB2EdgeLaw
public import Asymptotics.Families.GB2EdgeMarks
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Spacing derivatives of smooth GB2 edge trials

Moving the contact with a spacing leaves the contributions from later
marks fixed. Each earlier penalty contributes the positive derivative
below. Agreement at three earlier marks identifies the entire trial.

## Deviations

These deterministic statements assume positive smoothing width. They
include the gamma axis. The double Pareto axis requires a separate argument.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Edge

noncomputable def markSlope (p : Trial) (y : ℝ) :=
  (p.w*p.k + (p.w*p.u + p.w*p.k)*exp ((y-p.w*p.b)/(p.w*p.u)))⁻¹

variable {p q : Trial}

theorem markSlope_pos (hu : 0 < p.u) (y : ℝ) : 0 < markSlope p y := by
  have hw := p.pos
  have hk := p.right
  unfold markSlope
  positivity

theorem markSlope_deriv (hu : 0 < p.u) (x y : ℝ) :
    HasDerivAt (fun t : ℝ ↦ penalty p.u p.k (y/p.w - (p.b+(t-x)/p.w))) (markSlope p y) x := by
  have hw := p.pos
  have h := ((((hasDerivAt_id' x).sub_const x).div_const p.w).const_add p.b).const_sub (y/p.w)
  convert (penalty_deriv hu p.right _).comp x h using 1
  · rfl
  simp only [markSlope, sub_self, zero_div, add_zero]
  rw [show (y/p.w-p.b)/p.u = (y-p.w*p.b)/(p.w*p.u) by field_simp,
    show p.w*p.k + (p.w*p.u + p.w*p.k)*exp ((y-p.w*p.b)/(p.w*p.u)) =
      p.w*(p.k + (p.u+p.k)*exp ((y-p.w*p.b)/(p.w*p.u))) by ring,
    mul_inv_rev]
  ring

theorem markSlope_identify (hu : 0 < p.u) (hu' : 0 < q.u) {x y z : ℝ}
    (hxy : x < y) (hyz : y < z)
    (hx : markSlope p x = markSlope q x) (hy : markSlope p y = markSlope q y)
    (hz : markSlope p z = markSlope q z) : p = q := by
  obtain ⟨h₁,h₂,h₃⟩ := marks_identify (mul_pos p.pos hu) (mul_pos q.pos hu')
    (mul_nonneg p.pos.le p.right) (mul_nonneg q.pos.le q.right) hxy hyz hx hy hz
  have hw : p.w = q.w := by
    simpa only [← mul_add, p.unit, q.unit, mul_one] using congrArg₂ (· + ·) h₁ h₂
  rw [← hw] at h₁ h₂ h₃
  have hf := mul_left_cancel₀ p.pos.ne' h₁
  have hg := mul_left_cancel₀ p.pos.ne' h₂
  have hh := mul_left_cancel₀ p.pos.ne' h₃
  cases p
  cases q
  simp only at hw hf hg hh
  subst_vars
  rfl

end Asymptotics.GB2Edge
end
