module

public import Asymptotics.Families.NIGSideBase
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Face.Quadratic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finite-cone and matching-side fits

## Deviations

The side constraints are an arbitrary linear subspace in oriented
coordinates. They include both coordinate holds of the report.
-/

@[expose] public section
open Set Real MeasureTheory
open UnivariateML.NIG2Escape

namespace Asymptotics.NIGSide

def feasibleSet (p : V) (U : Submodule ℝ V) (side : Bool) : Set Param :=
  {q | 0 < q.2.2.1 ∧ |q.2.1| ≤ q.1 ∧ base q - p ∈ U ∧ (side = true → q.1 = q.2.1)}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : V}

def Wins (s : IIDSample P (law p)) (U : Submodule ℝ V) (side : Bool)
    (n : ℕ) (ω : Ω) (q : Param) : Prop :=
  q ∈ feasibleSet p U side ∧
    IsMaxOn (sampleLogLikelihood s NIGDistinctEscape.nigLog n ω) (feasibleSet p U side) q

@[simp] theorem base_point (p : V) (t : ℝ) : base (point p t) = p := by
  ext i
  fin_cases i <;> rfl

@[simp] theorem gap_point (p : V) (t : ℝ) : gap (point p t) = t := by
  simp [gap,point]

@[simp] theorem point_base (q : Param) : point (base q) (gap q) = q := by
  simp [point,base,gap]

theorem base_continuous : Continuous base := by
  apply (PiLp.continuous_toLp (p:=2) (β:=fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_snd.fst
  · exact continuous_snd.snd.fst
  · exact continuous_snd.snd.snd

theorem gap_continuous : Continuous gap := by unfold gap; fun_prop

theorem point_mem (hp : p ∈ domain) (U : Submodule ℝ V) (side : Bool) :
    point p 0 ∈ feasibleSet p U side := by
  simp only [feasibleSet,mem_ofPred_eq,base_point,sub_self]
  exact ⟨hp.2, by simp [point,abs_of_pos hp.1], U.zero_mem, by simp [point]⟩

end Asymptotics.NIGSide
