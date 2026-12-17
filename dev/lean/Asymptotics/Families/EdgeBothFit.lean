module

public import Asymptotics.Families.EdgeLineFamilies

set_option linter.style.header false

/-! # Two moment constraints with free shape

The original restrictions use the mean and variance of the unit half law.
A local graph solves simultaneously for log broad width and shape.

## Deviations

Shape feasibility is imposed separately. At half Laplace the first-order
criterion is flat along a segment and the gain needs a finer scale.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

def bothSet (μ : ℝ → Measure ℝ) (m v d a : ℝ) (z : JointParam) : Prop :=
  lineMean μ v d a z ∧ lineSD μ m v d a z

def BothChart (v : ℝ) (S : ℝ → ℝ → JointParam → Prop) (G : ℝ × ℝ → JointParam) : Prop :=
  G (0, 0) = (jointPoint v).truth ∧ ContDiffAt ℝ 1 G (0, 0) ∧
  ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0, 0), (jointPoint v).truth),
    0 ≤ p.1.2 → (S p.1.1 p.1.2 p.2 ↔ p.2 = G p.1)

noncomputable def lapWidth (a : ℝ) := sqrt (1 - a ^ 2)

noncomputable def lapJoin (a : ℝ) := 1 + a - lapWidth a

noncomputable def lapParam (a : ℝ) : JointParam :=
  WithLp.toLp 2 ![log (lapWidth a), 1]

noncomputable def lapGain (M a : ℝ) :=
  -log (a + lapWidth a) + lapJoin a / lapWidth a + (1 - 1 / lapWidth a) * M

theorem BothChart.truth {v : ℝ} {S : ℝ → ℝ → JointParam → Prop} {G : ℝ × ℝ → JointParam}
    (h : BothChart v S G) : S 0 0 (jointPoint v).truth := (h.2.2.self_of_nhds le_rfl).mpr h.1.symm

end Asymptotics.ThinEdge
