module

public import Asymptotics.Families.NormalFaceDecision
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-! # Joint reports in the normal convolution chart

The shape coordinate is a power of the width ratio. The normal branch
has zero width and zero gain over the fitted normal. The third component
is nonnegative on both branches.

## Deviations

Observations are standardized. The likelihood is per observation until
the report multiplies the gain by twice the sample size.
-/

@[expose] public section
open Real
namespace Asymptotics.NormalFaceFit
open BoundaryQuadratic

abbrev Report := ℝ × ℝ × ℝ × ℝ × ℝ
abbrev Point := ℝ × ℝ × ℝ

variable {n : ℕ}

noncomputable def proxy (x : Fin n → ℝ) (a z b : ℝ) : Report :=
  let Z := √(n : ℝ) * z
  let u := projected b Z
  (√(n : ℝ) * a, √(n : ℝ) * (second x - 1) / 2, u,
    if Z ≤ 0 then 1 else 0, 2 * b * u^2)

noncomputable def report (x : Fin n → ℝ) (a : ℝ) (gain : ℝ → ℝ → ℝ → ℝ)
    (k : ℕ) (p : Point) : Report :=
  let g := if p.2.2 = 0 then 0 else excess x a gain p.1 p.2.1 p.2.2
  (√(n : ℝ) * p.1, √(n : ℝ) * (p.2.1 - 1), √(n : ℝ) * p.2.2^k,
    if p.2.2 = 0 then 1 else 0, 2 * n * g)

/-- The local properties of a global optimizer used by the joint law. -/
def Optimal (x : Fin n → ℝ) (a z : ℝ) (gain : ℝ → ℝ → ℝ → ℝ)
    (δ : ℝ) (p : Point) : Prop :=
  (p.2.2 = 0 ↔ √(n : ℝ) * z ≤ 0) ∧
    ((p = (a, scale x a, 0)) ∨
      ((a = first x ∨ (a = 0 ∧ p.1 = 0)) ∧ |p.1| ≤ δ ∧ |p.2.1 - 1| ≤ δ ∧
      0 < p.2.2 ∧ p.2.2 ≤ δ ∧ 0 ≤ excess x a gain p.1 p.2.1 p.2.2 ∧
      ∀ t : ℝ, 0 < t → t ≤ δ →
        excess x a gain a (scale x a) t ≤ excess x a gain p.1 p.2.1 p.2.2))

end Asymptotics.NormalFaceFit
