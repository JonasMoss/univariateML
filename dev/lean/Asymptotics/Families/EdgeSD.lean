module

public import Asymptotics.Families.EdgeMomentFamilies

set_option linter.style.header false

/-! # The full quadratic restriction at fixed standard deviation

In oriented units a and b are the narrow and broad widths. Dividing
the variance by its value at the half law gives the quadratic below.
All positive broad widths solving the equation are eligible.

## Deviations

The parameter q is defined from finite moments with positive variance
in the application. The quadratic itself is defined for any real q.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

def SDQuad (q a b : ℝ) : Prop := b ^ 2 + q * a * b + a ^ 2 = 1

noncomputable def sdRatio (μ : Measure ℝ) :=
  let J := ∫ x, x ^ 2 ∂μ
  J / (J - (∫ x, x ∂μ) ^ 2) - 2

theorem sdQuad_iff {J g : ℝ} (hg : 0 < g) (a b : ℝ) :
    SDQuad (J / g - 2) a b ↔ g * (b - a) ^ 2 + J * a * b = g := by
  unfold SDQuad
  field_simp
  constructor <;> intro h <;> linarith

end Asymptotics.ThinEdge
