module

public import Asymptotics.Families.NIGNormalDecisionGradient
public import Asymptotics.Families.NIGContinuationNormalQuadratic
public import Asymptotics.Families.NIGBoundaryHeldChart
public import Asymptotics.Families.NIGContinuationNormalConfine
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # NIG likelihood and moment coordinates at standard normal truth

The second coordinate is the variance minus one. Each mask uses the
same ambient space. Its tangent coordinates map to exact moment
coordinates through the corresponding nonlinear chart.

## Deviations

Work in standardized units. When both location and tilt are held,
compatibility requires their sum to vanish. The ordinary likelihood
formula here is used only at positive fourth coordinate.
-/

@[expose] public section
open Set Real RealInnerProductSpace
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation NIGNormalConeChart
open NIGBoundaryNormalSeam NIGBoundaryHeldChart NIGContinuationNormalQuadratic

def trials (m : Mask) : Set Param := {p | p ∈ feasible ∧ match m with
  | .free => True
  | .location k => p.2.2.2 = -k
  | .both k => p.2.2.2 = -k ∧ p.2.1 = k}

noncomputable def coords (p : Param) : V :=
  let a := p.1
  let b := p.2.1
  let d := p.2.2.1
  let g := sqrt (a^2-b^2)
  WithLp.toLp 2 ![center b d g p.2.2.2, variance a d g - 1, A a b d g, B a d g]

noncomputable def chart (m : Mask) (u : V) : V :=
  let v := 1 + u 1
  match m with
  | .free => u
  | .location k => WithLp.toLp 2 ![u 0,u 1,smallRoot (u 0+k) v (u 3),u 3]
  | .both k => WithLp.toLp 2
      ![k*v/(1+k^2*v*u 3)-k,u 1,k*sqrt v*u 3,u 3]

noncomputable def truth (x : ℝ) := -log (2*π)/2-x^2/2

noncomputable def actual (u : V) (x : ℝ) :=
  log (density (alpha (u 2) (u 3)) (beta (u 2) (u 3)) (delta (u 2) (u 3))
    (y (u 2) (u 3) ((x-u 0)/sqrt (1+u 1)))) - log (1+u 1)/2

noncomputable def proxy (u : V) (x : ℝ) :=
  smoothSecond (u 2) (u 3) ((x-u 0)/sqrt (1+u 1)) - log (1+u 1)/2

noncomputable def quad (u : V) (x : ℝ) := quadratic (u 0) (u 1) (u 2) (u 3) x

noncomputable def weight (x : ℝ) := (1+|x|)^8

noncomputable def residual (u : V) (x : ℝ) :=
  actual u x - truth x - ⟪u,score x⟫ - quad u x

end Asymptotics.NIGNormalFit
