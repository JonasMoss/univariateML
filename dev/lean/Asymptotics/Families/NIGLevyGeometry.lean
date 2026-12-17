module

public import Asymptotics.Families.NIGLevyModel
public import Asymptotics.Families.NIGLevyScoreHeld
import Mathlib.Tactic

set_option linter.style.header false

/-! # Two Lévy models in the ambient zero-rate chart

The held-location chart drops the middle score and restricts the
information matrix before projection. Its last axis maps to exactly
the same noise direction as in the unrestricted chart.

## Deviations

The held value is the true threshold. Both models estimate shape
and noise and keep the tempering rate separate.
-/

@[expose] public section
open Set
namespace Asymptotics.NIGLevyExpansion

variable {h : ℝ}

noncomputable def freeModel (hh : 0 < h) : Geometry false h 3 where
  S := NIGLevyScore.score h
  J := NIGLevyScore.information h
  i := 2
  lift := ContinuousLinearMap.id ℝ V
  mom := NIGLevyScore.scoreMoments hh
  noise _ := rfl
  axis := rfl
  range_iff v := by simp
  iso := isometry_id
  scores x := by simp [ContinuousLinearMap.adjoint_id]
  info v := by simp [ContinuousLinearMap.adjoint_id]

open NIGLevyScore (heldIndex)

private theorem heldIndex_range : (1 : Fin 3) ∉ Set.range heldIndex := by
  rintro ⟨j,hj⟩
  fin_cases j <;> revert hj <;> decide

noncomputable def heldModel (hh : 0 < h) : Geometry true h 2 where
  S := NIGLevyScore.heldScore h
  J := NIGLevyScore.heldInformation h
  i := 1
  lift := Held.includeCoordinates heldIndex
  mom := NIGLevyScore.held_scoreMoments hh
  noise v := Held.includeCoordinates_free heldIndex v 1
  axis := Held.includeCoordinates_single heldIndex 1
  range_iff v := by
    constructor
    · rintro ⟨u,rfl⟩ _
      exact Held.includeCoordinates_held heldIndex u heldIndex_range
    intro hv
    let u : EuclideanSpace ℝ (Fin 2) := WithLp.toLp 2 ![v 0,v 2]
    refine ⟨u,?_⟩
    ext j
    fin_cases j
    · exact Held.includeCoordinates_free heldIndex u 0
    · exact (Held.includeCoordinates_held heldIndex u heldIndex_range).trans (hv rfl).symm
    · exact Held.includeCoordinates_free heldIndex u 1
  iso := Held.includeCoordinates_isometry heldIndex
  scores x := by
    ext j
    rw [Held.includeCoordinates_adjoint_apply]
    fin_cases j <;> rfl
  info v := by
    rw [NIGLevyScore.heldInformation,← Held.includeCoordinates_information,
      Held.information_operator]
    rfl

end Asymptotics.NIGLevyExpansion
