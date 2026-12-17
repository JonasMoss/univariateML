module

public import Asymptotics.Families.NIGLevyGlobal
public import Asymptotics.Families.NIGIGLocal
public import Asymptotics.Families.NIGLevyExclusion
public import Asymptotics.Families.NIGIGClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # Zero-rate likelihood for the Lévy corner

The base coordinates are shape increment, threshold and noise.

## Deviations

Use right-oriented distances at threshold zero. At zero noise the
log likelihood is used only on supported samples.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGIGExpansion NIGDistinctEscape NIGLevyFit NIGSecondIGTrace

abbrev V := EuclideanSpace ℝ (Fin 3)

noncomputable def setNoise (v : V) (d : ℝ) : V := WithLp.toLp 2 ![v 0,v 1,d]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h : ℝ}

noncomputable def ll (s : IIDSample P (law h 0)) (n : ℕ) (ω : Ω) (u : V) :=
  ∑ i ∈ Finset.range n, logModel (h+u 0) 0 (u 1) (u 2) (s.obs i ω)

noncomputable def shift (h : ℝ) (q : ℝ × ℝ × ℝ × ℝ) : V :=
  WithLp.toLp 2 ![q.1-h,q.2.2.1,q.2.2.2]

def Close (held : Bool) (s : IIDSample P (law h 0)) (n : ℕ) (ω : Ω) (p : Param) :=
  p ∈ trials held 0 ∧ ∀ q ∈ trials held 0, sampleLogLikelihood s nigLog n ω q ≤
    sampleLogLikelihood s nigLog n ω p + (n:ℝ)⁻¹/2

end Asymptotics.NIGLevyExpansion
