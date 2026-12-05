module

public import Asymptotics.Families.NIGBoundaryIGSeam
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real
namespace Asymptotics.NIGContinuationIGInformation

/-- The five Laurent monomials occurring in the IG seam are linearly
independent on the positive half-line, including the constant. -/
theorem laurent_independent {a b c d e : ℝ}
    (h : ∀ y : ℝ, 0 < y → a*y+b+c/y+d/y^2+e/y^3=0) :
    a=0 ∧ b=0 ∧ c=0 ∧ d=0 ∧ e=0 := by
  have h1 := h 1 (by norm_num)
  have h2 := h 2 (by norm_num)
  have h3 := h 3 (by norm_num)
  have h4 := h 4 (by norm_num)
  have h5 := h 5 (by norm_num)
  norm_num at h1 h2 h3 h4 h5
  exact ⟨by linarith,by linarith,by linarith,by linarith,by linarith⟩

noncomputable def shapeScore (h t y : ℝ) :=
  1/(2*h)+t/sqrt (2*h*t)-1/(2*y)
noncomputable def rateScore (h t y : ℝ) :=
  h/sqrt (2*h*t)-y
noncomputable def locationScore (h t y : ℝ) :=
  3/(2*y)-h/(2*y^2)+t
noncomputable def noiseScore (h t y : ℝ) :=
  3/(8*y)-3*h/(4*y^2)+h^2/(8*y^3)-h*t^2/(2*sqrt (2*h*t))

/-- Independence modulo constants, the strict information-rank
condition for a positive IG truth in the four reported chart coordinates. -/
theorem score_independent_mod_constant {h t a b c d C : ℝ} (hh : 0<h)
    (he : ∀ y : ℝ, 0<y →
      a*shapeScore h t y+b*rateScore h t y+c*locationScore h t y+d*noiseScore h t y=C) :
    a=0 ∧ b=0 ∧ c=0 ∧ d=0 := by
  have H : ∀ y : ℝ, 0<y →
      (-b)*y+(a*(1/(2*h)+t/sqrt (2*h*t))+b*(h/sqrt (2*h*t))+c*t-
        d*(h*t^2/(2*sqrt (2*h*t)))-C)+
      (-a/2+3*c/2+3*d/8)/y+(-c*h/2-3*d*h/4)/y^2+(d*h^2/8)/y^3=0 := by
    intro y hy
    have E := he y hy
    unfold shapeScore rateScore locationScore noiseScore at E
    linear_combination E
  obtain ⟨hb,_,ha,hc,hd⟩ := laurent_independent H
  have hd' : d=0 := by
    have hd₀ : d*h^2=0 := by linarith
    exact (mul_eq_zero.mp hd₀).resolve_right (pow_ne_zero _ hh.ne')
  subst d
  have hc' : c=0 := by
    simp at hc
    exact hc.resolve_right hh.ne'
  subst c
  have ha' : a=0 := by linarith
  exact ⟨ha',by linarith,rfl,rfl⟩

#print axioms laurent_independent
#print axioms score_independent_mod_constant
end Asymptotics.NIGContinuationIGInformation
end
