module

public import Asymptotics.Families.EdgeBothLapJoin
public import Asymptotics.Families.EdgeBothChart

set_option linter.style.header false

/-! # Half-Laplace contact controls the regular coordinates

At fixed thin width the shape-one join bounds every nearby feasible
join from above. The difference controls the distance to the shape-one
log-width and shape pair.

## Deviations

The shape bound is one. Both population moments are held.
-/

public section

open Filter Topology
namespace Asymptotics.ThinEdge

theorem lap_chart :
    ∃ K > (0 : ℝ), ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0, 0), (jointPoint 1).truth),
      0 ≤ p.1.2 → 1 ≤ p.2 1 → bothSet powerHalf 0 1 p.1.1 p.1.2 p.2 →
      p.1.1 ≤ lapJoin p.1.2 ∧
      dist p.2 (lapParam p.1.2) ≤ K * (lapJoin p.1.2 - p.1.1) := by
  obtain ⟨G, hg⟩ := power_both_chart one_pos
  exact lap_comparison hg (power_bothJoin_neg one_pos)

end Asymptotics.ThinEdge
