module

public import Asymptotics.Families.NIGFaceSeparation
public import Asymptotics.Families.CauchyLocScale
public import Asymptotics.Families.NIGCauchyRace
public import Asymptotics.Face.BoundProbability
import Mathlib.Tactic

/-!
# The Cauchy apex as a submodel of the NIG cone

## Deviations

Observations are standardized at the true Cauchy law. The subspace
controls the location and scale coordinates. The held tilt is zero.
-/

set_option linter.style.header false

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGCauchy

abbrev V := CauchyLocScale.Parameter

noncomputable def truth : Param := (0,0,1,0)

noncomputable def base (q : Param) : V := WithLp.toLp 2 ![q.2.2.2,q.2.2.1]

noncomputable def center : V := base truth

theorem center_mem : center ∈ CauchyLocScale.domain := show (0:ℝ) < 1 from zero_lt_one

theorem base_continuous : Continuous base := by
  apply (PiLp.continuous_toLp (p:=2) (β:=fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_snd.snd.snd
  · exact continuous_snd.snd.fst

def feasibleSet (U : Submodule ℝ V) (held apex : Bool) : Set Param :=
  {q | 0 < q.2.2.1 ∧ |q.2.1| ≤ q.1 ∧ base q - center ∈ U ∧
    (held = true → q.2.1 = 0) ∧ (apex = true → q.1 = 0)}

theorem truth_mem (U : Submodule ℝ V) (held apex : Bool) :
    truth ∈ feasibleSet U held apex := by
  simp [feasibleSet,center,truth]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def Wins (s : IIDSample P (cauchyMeasure 0 1)) (U : Submodule ℝ V) (held apex : Bool)
    (n : ℕ) (ω : Ω) (q : Param) : Prop :=
  q ∈ feasibleSet U held apex ∧
    IsMaxOn (sampleLogLikelihood s NIGDistinctEscape.nigLog n ω) (feasibleSet U held apex) q

end Asymptotics.NIGCauchy
