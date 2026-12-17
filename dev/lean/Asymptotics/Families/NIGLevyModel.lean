module

public import Asymptotics.Families.NIGLevyBase
import Mathlib.Tactic

set_option linter.style.header false

/-! # Coordinate restrictions of the Lévy base experiment

A linear isometry puts the free coordinates into the ambient base
chart. Both restrictions retain the noise axis.

## Deviations

The threshold can be fixed at truth or free. No other holds enter.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
structure Geometry (held : Bool) (h : ℝ) (d : ℕ) where
  S : ℝ → EuclideanSpace ℝ (Fin d)
  J : Matrix (Fin d) (Fin d) ℝ
  i : Fin d
  lift : EuclideanSpace ℝ (Fin d) →L[ℝ] V
  mom : ScoreMoments (law h 0) S J
  noise : ∀ v, (lift v) 2 = v i
  axis : lift (EuclideanSpace.single i 1) = EuclideanSpace.single 2 1
  range_iff : ∀ v : V, v ∈ Set.range lift ↔ (held = true → v 1 = 0)
  iso : Isometry lift
  scores : ∀ x, S x = lift.adjoint (NIGLevyScore.score h x)
  info : ∀ v, lift.adjoint (op (NIGLevyScore.information h) (lift v)) = op J v

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {h : ℝ} {held : Bool} {d : ℕ}
  (g : Geometry held h d) (s : IIDSample P (law h 0))

noncomputable def Geometry.projected (n : ℕ) (ω : Ω) :=
  g.lift (NIGNoiseDecision.fit g.J g.i (normalizedScore s g.S n ω))

noncomputable def Geometry.signal (n : ℕ) (ω : Ω) :=
  NIGNoiseDecision.inward g.J g.i (normalizedScore s g.S n ω)

end Asymptotics.NIGLevyExpansion
