module

public import Asymptotics.Families.FKMLPivotBasic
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
  (v 0 / t - v 1 / t ^ 2) • locAxis + v 0 • scaleAxisSS + v 1 • fastAxisBoth + v 2 • slowAxis

theorem multiAxis_coord (t : ℝ) (v : V) :
    multiAxis t v 0 = v 0 / t - v 1 / t ^ 2 ∧ multiAxis t v 1 = v 0 ∧
    multiAxis t v 2 = v 1 ∧ multiAxis t v 3 = v 2 := by
  simp [multiAxis, locAxis, scaleAxisSS, fastAxisBoth, slowAxis]

theorem multi_inner (t r p : ℝ) (v : V) :
    ⟪scoreVector t r p, multiAxis t v⟫ = ⟪score t r p, v⟫ := by
  obtain ⟨h₀, h₁, h₂, h₃⟩ := multiAxis_coord t v
  rw [vector_inner, h₀, h₁, h₂, h₃]
  simp [score, PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply, fullScore, projection]
  ring

def axisMap (t : ℝ) : V →ₗ[ℝ] ScoreSpace where
  toFun := multiAxis t
  map_add' v w := by
    simp only [multiAxis, PiLp.add_apply, add_div, add_sub_add_comm, add_smul]
    abel
  map_smul' c v := by
    simp only [multiAxis, PiLp.smul_apply, smul_eq_mul, RingHom.id_apply, smul_add,
      smul_smul, mul_sub, mul_div_assoc]

end Asymptotics.FKMLMixed
