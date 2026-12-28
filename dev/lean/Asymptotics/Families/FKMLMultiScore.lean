module

public import Asymptotics.Families.FKMLMixedScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML score in the full endpoint-preserving tangent space

## Deviations
Issue #114. The fractional end is oriented to the left. The tangent
coordinates are log scale, fast shape and slow shape in that order.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def multiAxis (t : ℝ) (v : V) : ScoreSpace :=
  (v 0 / t - v 1 / t ^ 2) • EuclideanSpace.single 0 1 + v 0 • EuclideanSpace.single 1 1 +
    v 1 • EuclideanSpace.single 2 1 + v 2 • EuclideanSpace.single 3 1

theorem multiAxis_coord (t : ℝ) (v : V) :
    multiAxis t v 0 = v 0 / t - v 1 / t ^ 2 ∧ multiAxis t v 1 = v 0 ∧
    multiAxis t v 2 = v 1 ∧ multiAxis t v 3 = v 2 := by
  simp [multiAxis]

theorem multi_inner (t r p : ℝ) (v : V) :
    ⟪scoreVector t r p, multiAxis t v⟫ = ⟪score t r p, v⟫ := by
  obtain ⟨h₀, h₁, h₂, h₃⟩ := multiAxis_coord t v
  rw [vector_inner, h₀, h₁, h₂, h₃]
  simp [score, PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply, fullScore, projection]
  ring

def axisMap (t : ℝ) : V →ₗ[ℝ] ScoreSpace where
  toFun := multiAxis t
  map_add' v w := by
    ext i
    fin_cases i <;> simp [multiAxis]
    ring
  map_smul' c v := by
    ext i
    fin_cases i <;> simp [multiAxis]
    ring

end Asymptotics.FKMLMixed
