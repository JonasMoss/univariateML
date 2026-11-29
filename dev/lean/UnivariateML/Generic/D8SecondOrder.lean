module

public import Mathlib.Basic.Real.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
The two fixed-shape charts use the same quadratic coefficient after the
scale change. These are coefficient identities. The differentiated
uniform likelihood expansion and confinement of the profiled nuisance
parameter are separate analytic steps.
-/

@[expose] public section

namespace UnivariateML.D8SecondOrder

/-- On the relative equidispersion seam, the first inward coefficient
in the beta-binomial chart is a negative square. -/
theorem beta_binomial_first_order {a m c : ℝ} (ha : 0 < a) (hc : 0 < c) :
    let f₂ := m^2*(1+1/a);
    -a*(a+1)/2*(1/c-1/(c+1))-f₂/2+((a+1)*m+f₂/2)/(c+1) =
      -(a+1)*(a-c*m)^2/(2*a*c*(c+1)) := by
  dsimp
  field_simp [ha.ne',hc.ne',(show 0 < c+1 by positivity).ne'] <;> ring

/-- Evaluating the quadratic coefficients at the optimized NB face and
including the squared-slope correction gives the stated beta-binomial
coefficient and its beta-negative-binomial scale multiple. -/
theorem equidispersion_quadratic {a m : ℝ} (ha : 0 < a) (hm : 0 < m) (f₃ : ℝ) :
    let f₂ := m^2*(1+1/a)
    let c := a/m
    let p := m/(a+m)
    let B := -(2*a^3*f₃-2*a^3*m^3+3*a^3*m^2+4*a^2*m*f₃-4*a^2*m^4+
      3*a^2*m^2-9*a*m^4+2*a*m^3-5*m^4)/(12*a*(a+m)^2)
    let A₁' := a*(a+1)/2*(1/c^2-1/(c+1)^2)-((a+1)*m+f₂/2)/(c+1)^2
    let A₂ := -a*(a+1)*(2*a+1)/12*(1/c^2-1/(c+1)^2)-(2*f₃+3*f₂)/12+
      ((a+1)^2*m+(a+1)*f₂+(2*f₃+3*f₂)/6)/(2*(c+1)^2)
    let C₁ := a*(a-1)/2*(1/(1-p)-1)+f₂/(2*p)-(a*m+f₂/2)
    let C₁' := a*(a-1)/(2*(1-p)^2)-f₂/(2*p^2)
    let C₂ := -a*(a-1)*(2*a-1)/12*(1/(1-p)^2-1)-
      (2*f₃+3*f₂)/(12*p^2)+(a^2*m+a*f₂+(2*f₃+3*f₂)/6)/2
    let I := a/(1-p)^2 + m/p^2
    A₁' = 0 ∧ A₂ = B ∧ C₁ = 0 ∧ C₁' = -(a+m)^2/a ∧
      C₂+C₁'^2/(2*I) = (a+m)^2*B/m^2 := by
  intro f₂ c p B A₁' A₂ C₁ C₁' C₂ I
  have h := (add_pos ha hm).ne'
  have hc : c+1 = (a+m)/m := by dsimp [c]; field_simp [hm.ne']
  have hp : 1-p = a/(a+m) := by dsimp [p]; field_simp [h]; ring
  have hA : A₁' = 0 := by
    unfold A₁'
    rw [hc]
    dsimp [c,f₂]
    field_simp [ha.ne',hm.ne',h] <;> ring
  have hB : A₂ = B := by
    unfold A₂
    rw [hc]
    dsimp [c,f₂,B]
    field_simp [ha.ne',hm.ne',h] <;> ring
  have hC : C₁ = 0 := by
    unfold C₁
    rw [hp]
    dsimp [p,f₂]
    field_simp [ha.ne',hm.ne',h] <;> ring
  have hD : C₁' = -(a+m)^2/a := by
    unfold C₁'
    rw [hp]
    dsimp [p,f₂]
    field_simp [ha.ne',hm.ne',h] <;> ring
  have hI : I = (a+m)^3/(a*m) := by
    unfold I
    rw [hp]
    dsimp [p]
    field_simp [ha.ne',hm.ne',h] <;> ring
  refine ⟨hA,hB,hC,hD,?_⟩
  rw [hD,hI]
  unfold C₂
  rw [hp]
  dsimp [p,f₂,B]
  field_simp [ha.ne',hm.ne',h] <;> ring

end UnivariateML.D8SecondOrder
end
