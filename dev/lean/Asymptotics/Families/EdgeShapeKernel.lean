module

public import Asymptotics.Families.EdgeSampleWindow
public import Asymptotics.Families.EdgeFreeFamilies

set_option linter.style.header false

/-! # Compact shape coordinates for free two-piece half laws

The parameter t is reciprocal shape. At t = 0 the kernel may be
discontinuous, as at the edges of a limiting uniform law. The radial
upper bound applies to every shape, including the limit.

## Deviations

Only finite shapes can be true in this chart. The minimum fitted shape
is positive and the kernel has unit height before normalization.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

noncomputable def powerK (t y : ℝ) :=
  if t = 0 then (if y ≤ 1 then (1 : ℝ) else 0) else exp (-powPhi t⁻¹ y)

noncomputable def studentK (t y : ℝ) :=
  if t = 0 then exp (-(y^2 / 2)) else exp (-stuPhi t⁻¹ y)

noncomputable def shapePeak (K : ℝ → ℝ → ℝ) (t : ℝ) :=
  (∫ y in Ioi (0 : ℝ), K t y)⁻¹

structure ShapeKernel (K : ℝ → ℝ → ℝ) (m : ℝ) : Prop where
  min_pos : 0 < m
  zero : ∀ t ∈ Icc 0 m⁻¹, K t 0 = 1
  nonneg : ∀ t ∈ Icc 0 m⁻¹, ∀ y ≥ 0, 0 ≤ K t y
  decreasing : ∀ t ∈ Icc 0 m⁻¹, AntitoneOn (K t) (Ici 0)
  usc : UpperSemicontinuousOn (Function.uncurry K) (Icc 0 m⁻¹ ×ˢ Ici 0)
  cont : ∀ t ∈ Icc 0 m⁻¹, ∀ y ≥ 0, y ≠ 1 →
    ContinuousWithinAt (Function.uncurry K) (Icc 0 m⁻¹ ×ˢ Ici 0) (t, y)
  tail : ∃ C > 0, ∀ t ∈ Icc 0 m⁻¹, ∀ y ≥ 0, K t y ≤ C / (1 + y^2 / 2)

abbrev ShapeTrial := ℝ × ℝ × ℝ × ℝ

def ValidShape (m : ℝ) (z : ShapeTrial) :=
  0 ≤ z.2.1 ∧ 0 ≤ z.2.2.1 ∧ 0 < z.2.1 + z.2.2.1 ∧ z.2.2.2 ∈ Icc 0 m⁻¹

noncomputable def shapeDensity (K : ℝ → ℝ → ℝ) (x : ℝ) (z : ShapeTrial) :=
  let (d, a, b, t) := z
  if (a = 0 ∧ x < d) ∨ (b = 0 ∧ d < x) then 0 else
    shapePeak K t / (a+b) * K t (max (x-d) 0 / b + max (d-x) 0 / a)

end Asymptotics.ThinEdge
