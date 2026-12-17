module

public import Asymptotics.Families.EdgeBothCompact

set_option linter.style.header false

/-! # Global existence under two held moments

Apply the common measurable maximization theorem on a compact local
restriction. Localization bounds the unrestricted likelihood outside
a neighborhood of truth, including competing constrained branches.

## Deviations

Shape is finite and the broad width is positive. The lower bound on
shape is inclusive. The existence construction may use the fixed truth
and need only maximize with probability tending to one.
-/

public section

open Set Filter Topology Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {v : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}

theorem power_both_exists (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) (h : BothChart v S G) :
    ∃ D A r, LineFit s (power (powerScale v)) (fun u ↦ log (powerScale u))
      powPhi v (powerScale v) 1 S D A r :=
  power_line_exists_of_compact hv s (h.compact one_pos hv)

theorem student_both_exists (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v)))
    (h : BothChart v S G) :
    ∃ D A r, LineFit s (student (studentScale v)) (fun u ↦ log (studentScale u))
      stuPhi v (studentScale v) 2 S D A r :=
  student_line_exists_of_compact hv s (h.compact two_pos hv)

end Asymptotics.ThinEdge
