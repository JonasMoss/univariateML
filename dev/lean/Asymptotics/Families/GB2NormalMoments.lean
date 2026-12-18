module

public import Asymptotics.Families.GB2NormalScaled
import all Asymptotics.Special.Binet
public import Mathlib.Analysis.Calculus.DSlope
public import Mathlib.Analysis.Calculus.ContDiff.Basic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! # The six moments in the GB2 likelihood at normal truth

Scale a chart direction by t. Remove the empirical score and add the
population information penalty. The remainder divided by t² extends
smoothly to t = 0. Its value there vanishes in every direction at the
normal moments, including the log gamma faces.

## Deviations

The exact identities concern the polynomial approximation. The likelihood
comparison uses standardized log observations and twice the log ratio.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Normal
open GB2NormalQuadratic EMGNormalMoments
noncomputable section

abbrev Moments := Fin 7 → ℝ

def powers (y : ℝ) : Moments := fun i ↦ y ^ i.val
def gaussian : Moments := ![1,0,1,0,3,0,15]

def penalty (u v x h : ℝ) :=
  (u+x)^2 + 2*(v+h/2)^2 + 2*x^2/3 + h^2/6

def a (t v : ℝ) := -v * dslope exp 0 (-v*t)
def b (t v : ℝ) := v^2 * dslope (dslope exp 0) 0 (-v*t)

private theorem a_eq (t v : ℝ) : exp (-v*t) = 1 + t * a t v := by
  have h : -v*t*dslope exp 0 (-v*t) = exp (-v*t)-1 := Binet.A_identity _
  unfold a
  linarith

private theorem b_eq (t v : ℝ) : exp (-v*t) = 1 - v*t + t^2 * b t v := by
  have h : -v*t*dslope (dslope exp 0) 0 (-v*t) = dslope exp 0 (-v*t)-1 :=
    Binet.B_identity _
  rw [a_eq]
  unfold a b
  linear_combination v*t*h

/-- Taylor coefficients of the translated and rescaled raw moments.
Orders two, three and four have their lower terms removed. -/
def m2 (m : Moments) (t u v : ℝ) :=
  b t (2*v)*m 2 - 2*u*a t (2*v)*m 1 + u^2*exp (-(2*v)*t)*m 0

def m3 (m : Moments) (t u v : ℝ) :=
  a t (3*v)*m 3 + exp (-(3*v)*t)*(-3*u*m 2 + 3*t*u^2*m 1 - t^2*u^3*m 0)

def m4 (m : Moments) (t u v : ℝ) :=
  a t (4*v)*m 4 + exp (-(4*v)*t)*(-4*u*m 3 + 6*t*u^2*m 2 -
    4*t^2*u^3*m 1 + t^3*u^4*m 0)

def m5 (m : Moments) (t u v : ℝ) :=
  exp (-(5*v)*t)*(m 5 - 5*(t*u)*m 4 + 10*(t*u)^2*m 3 -
    10*(t*u)^3*m 2 + 5*(t*u)^4*m 1 - (t*u)^5*m 0)

def m6 (m : Moments) (t u v : ℝ) :=
  exp (-(6*v)*t)*(m 6 - 6*(t*u)*m 5 + 15*(t*u)^2*m 4 -
    20*(t*u)^3*m 3 + 15*(t*u)^4*m 2 - 6*(t*u)^5*m 1 + (t*u)^6*m 0)

def remainder (t : ℝ) (m : Moments) (p : Chart) :=
  let (u,v,x,h) := p
  penalty u v x h * m 0 - m2 m t u v + 2*x*m3 m t u v/3 + h*m4 m t u v/6 -
    2*x^2*(m 0/3 + (m 4+t*m4 m t u v)/6) - 4*x*h*m5 m t u v/15 -
      2*h^2*m6 m t u v/45

theorem remainder_zero (p : Chart) : remainder 0 gaussian p = 0 := by
  have hb : dslope (dslope exp 0) 0 0 = 1/2 := Binet.B_zero
  rw [dslope_same] at hb
  obtain ⟨u,v,x,h⟩ := p
  simp [remainder,penalty,m2,m3,m4,m5,m6,gaussian,a,b,hb]
  ring

private theorem scaled_pow (t u v y : ℝ) (k : ℕ) :
    ((y-t*u)/exp (t*v))^k = exp (-((k:ℝ)*v)*t)*(y-t*u)^k := by
  rw [div_pow,div_eq_inv_mul,← exp_nat_mul,← exp_neg]
  congr 2
  ring

private theorem moment2 (t u v y : ℝ) :
    ((y-t*u)/exp (t*v))^2 = y^2 - 2*t*(v*y^2+u*y) + t^2*m2 (powers y) t u v := by
  rw [scaled_pow]
  norm_num [m2,powers]
  rw [← neg_mul (2*v) t]
  linear_combination y^2*b_eq t (2*v) - 2*t*u*y*a_eq t (2*v)

private theorem moment3 (t u v y : ℝ) :
    ((y-t*u)/exp (t*v))^3 = y^3 + t*m3 (powers y) t u v := by
  rw [scaled_pow]
  norm_num [m3,powers]
  rw [← neg_mul (3*v) t]
  linear_combination y^3*a_eq t (3*v)

private theorem moment4 (t u v y : ℝ) :
    ((y-t*u)/exp (t*v))^4 = y^4 + t*m4 (powers y) t u v := by
  rw [scaled_pow]
  norm_num [m4,powers]
  rw [← neg_mul (4*v) t]
  linear_combination y^4*a_eq t (4*v)

private theorem moment5 (t u v y : ℝ) :
    ((y-t*u)/exp (t*v))^5 = m5 (powers y) t u v := by
  rw [scaled_pow]
  norm_num [m5,powers]
  ring

private theorem moment6 (t u v y : ℝ) :
    ((y-t*u)/exp (t*v))^6 = m6 (powers y) t u v := by
  rw [scaled_pow]
  norm_num [m6,powers]
  ring

theorem observation (t u v x h y : ℝ) :
    2*(approxLog (t*u) (exp (t*v)) (t*x) (t*h) y - logDensity 0 1 0 0 y) =
      2*t*linear (score y) (u,v,x,h) +
        t^2*(remainder t (powers y) (u,v,x,h) - penalty u v x h) := by
  rw [linear_score,approxLog,log_exp,expansion,moment2,moment3,moment4,moment5,moment6]
  have h0 : logDensity 0 1 0 0 y = -log (2*π)/2 - y^2/2 := by
    simp [logDensity,standardLog]
  rw [h0]
  simp only [remainder,show powers y 0 = 1 by simp [powers],show powers y 4 = y^4 by rfl]
  ring

theorem remainder_smooth :
    ContDiff ℝ 1 (fun w : (ℝ × Moments) × Chart ↦ remainder w.1.1 w.1.2 w.2) := by
  have ha : ContDiff ℝ 1 (dslope exp 0) :=
    contDiff_iff_contDiffAt.mpr fun x ↦ ((analyticAt_rexp (x := x)).dslope 0).contDiffAt
  have hb : ContDiff ℝ 1 (dslope (dslope exp 0) 0) :=
    contDiff_iff_contDiffAt.mpr fun x ↦ (((analyticAt_rexp (x := x)).dslope 0).dslope 0).contDiffAt
  simp only [remainder,penalty,m2,m3,m4,m5,m6,a,b]
  fun_prop

/-- The zeroth moment records mass so the identity commutes with summation. -/
def remainderMap (t : ℝ) (p : Chart) : Moments →ₗ[ℝ] ℝ where
  toFun m := remainder t m p
  map_add' m n := by
    simp only [remainder,m2,m3,m4,m5,m6,Pi.add_apply]
    ring
  map_smul' c m := by
    simp only [remainder,m2,m3,m4,m5,m6,Pi.smul_apply,RingHom.id_apply,smul_eq_mul]
    ring

end
end Asymptotics.GB2Normal
end
