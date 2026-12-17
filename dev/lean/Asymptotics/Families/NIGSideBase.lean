module

public import Asymptotics.Families.NIGRegular
public import Asymptotics.Families.NIGBoundaryProfiles
import all Asymptotics.Families.NIGQuasiUnimodal
import all UnivariateML.Family.NIGCollapse

set_option linter.style.header false

/-!
# Coordinates on the skew-Cauchy side of the NIG cone

## Deviations

We use oriented observations, so the heavy tail is on the right.
The coordinates are tilt, scale and location. The fourth coordinate
is the excess of shape over oriented tilt.
-/

@[expose] public section
open Set Real MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGExponent UnivariateML.NIGCollapse
open UnivariateML.NIGBessel

namespace Asymptotics.NIGSide

abbrev V := EuclideanSpace ℝ (Fin 3)

def domain : Set V := {p | 0 < p 0 ∧ 0 < p 1}

theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 0).continuous).inter
    (isOpen_lt continuous_const (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 1).continuous)

noncomputable def point (p : V) (t : ℝ) : Param := (p 0+t,p 0,p 1,p 2)

noncomputable def base (q : Param) : V := WithLp.toLp 2 ![q.2.1,q.2.2.1,q.2.2.2]

noncomputable def gap (q : Param) : ℝ := q.1 - q.2.1

noncomputable def neg (x : ℝ) : ℝ := max (-x) 0

noncomputable def logDensity (x : ℝ) (p : V) : ℝ := by
  classical
  exact if p∈domain then NIGDistinctEscape.nigLog x (point p 0) else 0

noncomputable def law (p : V) := LocalDensity.law logDensity p

theorem density_pos {p : V} (hp : p ∈ domain) (x : ℝ) :
    0 < NIGDistinctEscape.observationDensity (point p 0) x := by
  have ha : 0 < p 0 + 0 := by simpa using hp.1
  have hd : 0 < p 1 := hp.2
  have hq := UnivariateML.NIGExponent.qpos hd (x-p 2)
  unfold NIGDistinctEscape.observationDensity point density
  exact mul_pos (lt_of_lt_of_le (by positivity) (prefactor_bounds ha hd hq).1) (exp_pos _)

theorem law_eq {p : V} (hp : p ∈ domain) :
    law p = NIGDistinctEscape.observationLaw (point p 0) := by
  unfold law LocalDensity.law NIGDistinctEscape.observationLaw
  congr 1
  funext x
  rw [logDensity,ite_eq_left hp,NIGDistinctEscape.nigLog,exp_log (density_pos hp x)]

end Asymptotics.NIGSide
