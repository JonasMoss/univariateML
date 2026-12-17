module

public import Asymptotics.Families.NIGLevyFit

set_option linter.style.header false

/-! # Exact attainment events for the two Lévy fitting masks

An ordinary winner maximizes over all feasible finite trials. A winning
inverse Gaussian must support the data and dominate every such trial.
When the location is held, the same constraint applies to the threshold
of the inverse Gaussian in either orientation.

## Deviations

Only positive-rate inverse Gaussian witnesses enter the face event.
The definition allows ties and makes no assertion of attainment.
-/

@[expose] public section
open Set Real MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces
namespace Asymptotics.NIGLevySelect
open NIGDistinctEscape NIGLevyFit

variable {n : ℕ} (held : Bool) (μ : ℝ)

def RawFinite (y : Fin n → ℝ) (p : Param) : Prop :=
  p ∈ trials held μ ∧ ∀ q ∈ trials held μ,
    finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y p

def Finite (y : Fin n → ℝ) : Prop :=
  ∃ p, RawFinite held μ y p

def RawIG (y : Fin n → ℝ) (σ H T u : ℝ) : Prop :=
  0 < H ∧ 0 < T ∧ (held = true → u = μ) ∧ (∀ i, 0 < σ * (y i - u)) ∧
    ∀ p ∈ trials held μ, finLogLikelihood nigLog y p ≤ ∑ i, log (igDensity H T (σ * (y i - u)))

def IGWin (y : Fin n → ℝ) : Prop :=
  ∃ σ H T u, (σ = 1 ∨ σ = -1) ∧ RawIG held μ y σ H T u

/-- Separate measurable searches for ordinary and face optimizers. -/
structure Rule where
  ordinary : ∀ n : ℕ, (Fin n → ℝ) → Param
  face : ∀ n : ℕ, (Fin n → ℝ) → Param
  measurable_ordinary : ∀ n, Measurable (ordinary n)
  measurable_face : ∀ n, Measurable (face n)
  ordinary_spec : ∀ n y, Finite held μ y → RawFinite held μ y (ordinary n y)
  face_spec : ∀ n y, IGWin held μ y →
    let p := face n y
    (p.1 = 1 ∨ p.1 = -1) ∧ RawIG held μ y p.1 p.2.1 p.2.2.1 p.2.2.2

end Asymptotics.NIGLevySelect
