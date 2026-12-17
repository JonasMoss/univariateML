module

public import Asymptotics.Families.NIGNormalClosed
import Mathlib.Tactic

set_option linter.style.header false

/-! # Attainment events at normal truth

Ordinary winners dominate every finite trial. A boundary winner is a
supported, approachable moment vector of zero fourth coordinate whose
face value dominates the same trials.

## Deviations

Only the ordinary, Gaussian and positive-rate inverse Gaussian branches
are used here. The face definition requires positive variance.
-/

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation
open NIGDistinctEscape (nigLog)

def Win (m : Mask) {n : ℕ} (y : Fin n → ℝ) (u : V) :=
  (∃ p ∈ trials m, coords p = u ∧ ∀ q ∈ trials m,
    finLogLikelihood nigLog y q ≤ finLogLikelihood nigLog y p) ∨
  (u ∈ closure (coords '' trials m) ∧ u 3 = 0 ∧ 0 < 1 + u 1 ∧
    (∀ i, 0 < 1 + u 2 * ((y i-u 0)/sqrt (1+u 1))) ∧
    ∀ q ∈ trials m, finLogLikelihood nigLog y q ≤ ∑ i, proxy u (y i))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def data (s : IIDSample P (gaussianReal 0 1)) (n : ℕ) (ω : Ω) :=
  fun j : Fin n ↦ s.obs j ω

def Close (m : Mask) (s : IIDSample P (gaussianReal 0 1)) (n : ℕ) (ω : Ω) (p : Param) :=
  p ∈ trials m ∧ ∀ q ∈ trials m, sampleLogLikelihood s nigLog n ω q ≤
    sampleLogLikelihood s nigLog n ω p + (n:ℝ)⁻¹

end Asymptotics.NIGNormalFit
