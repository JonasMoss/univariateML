module
public import Asymptotics.Families.TukeyHeldLocationJump
import all Asymptotics.Families.TukeyHeldLocationJump
public import Asymptotics.Families.TukeyLambdaBase
import all UnivariateML.Family.AE1TukeyLambda

set_option linter.style.header false

public section
open Set MeasureTheory Filter Topology
namespace Asymptotics.TukeyPrincipalAlias
open Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda

/-- The two uniform representations coincide as probability measures,
not merely as densities away from their contacts. -/
theorem uniform_alias_law (m s : ℝ) :
    boundedQuantileLaw m s 1 = boundedQuantileLaw m (2*s) 2 := by
  unfold boundedQuantileLaw
  congr 1
  funext u
  rw [UnivariateML.AE1TukeyLambda.uniform_quantile _ (Or.inl rfl),
    UnivariateML.AE1TukeyLambda.uniform_quantile _ (Or.inr rfl)]
  ring

/-- The representation at two is excluded where shape is fitted freely
on the principal branch. This applies both with location free and held,
since even the wider fitting domain caps the shape at one. -/
theorem alias_two_outside_wideDomain {p : EuclideanSpace ℝ (Fin 3)}
    (h : p 2=2) : p ∉ wideDomain := by
  intro hp
  have hh : p 2≤1 := hp.2
  linarith

/-- A uniform gap in the reported shape separates the excluded alias
from every allowed fitted parameter, regardless of the nuisance values. -/
theorem alias_two_shape_gap {p : EuclideanSpace ℝ (Fin 3)}
    (hp : p∈wideDomain) : 1≤|p 2-2| := by
  have hh : p 2≤1 := hp.2
  rw [abs_of_nonpos (by linarith)]
  linarith

/-- A sequence reporting shape in the fitted branch with probability
tending to one cannot be consistent for the excluded alias at two. -/
theorem alias_two_incompatible {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (m : EstimatorSequence Ω ℝ)
    (hm : Tendsto (fun n ↦ P {ω | m.estimate n ω≤1}) atTop (𝓝 1)) :
    ¬ Consistent P m.estimate 2 := by
  intro hc
  have h := (tendstoInMeasure_iff_norm.mp hc) 1 one_pos
  have hle (n : ℕ) : P {ω | m.estimate n ω≤1} ≤
      P {ω | 1≤‖m.estimate n ω-(2:ℝ)‖} := by
    apply measure_mono
    intro ω hw
    change m.estimate n ω≤1 at hw
    change 1≤‖m.estimate n ω-(2:ℝ)‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith)]
    linarith
  have H := le_of_tendsto_of_tendsto hm h (Eventually.of_forall hle)
  exact one_ne_zero (le_antisymm H zero_le)

#print axioms uniform_alias_law
#print axioms alias_two_outside_wideDomain
#print axioms alias_two_shape_gap
#print axioms alias_two_incompatible

end Asymptotics.TukeyPrincipalAlias
end
