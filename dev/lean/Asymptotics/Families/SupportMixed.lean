module

public import Asymptotics.Endpoint.GEVCriticalMixed
public import PaperLib.Probability.FunctionalLimit.ContinuousMapping
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Edge.WindowMixed
public import Asymptotics.Edge.Joint

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.SupportMixed
open Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]

/-- Mixed critical/ordinary independent score limit, for an arbitrary
finite dimensional regular block. -/
alias critical_mixed_rows := Edge.Joint.rowSum_score

alias joint_of_mixed_char_any_tail := Threshold.joint_of_mixed_char

export Edge.Window (RareRows rareRows_constant fixed_window_rows_limit fractional_rows_crossing
  fractional_mixed_crossing mixed_tail_transfer crossing_disagreement
  crossing_nullMeasurable raw_score_aemeasurable)

end Asymptotics.SupportMixed
