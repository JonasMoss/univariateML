module

public import Asymptotics.Families.NIGLevyScore
public import Asymptotics.Families.NIGContinuationIGScoreMoments
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Tactic

set_option linter.style.header false

/-! # The NIG score with the threshold held at its true value

Both at positive rate and at the Lévy corner, deleting the threshold
coordinate preserves the Gaussian score conditions. The information
is restricted to the principal block before taking an inverse.

## Deviations

Scores are given for positive oriented distances. At the Lévy corner
the tempering rate is kept out of the Gaussian block.
-/

@[expose] public section
namespace Asymptotics
open NIGContinuationIGLaw NIGContinuationIGInformation

private theorem restrict_coordinates {d k : ℕ} {μ : MeasureTheory.Measure ℝ}
    {f : ℝ → EuclideanSpace ℝ (Fin d)} {g : ℝ → EuclideanSpace ℝ (Fin k)}
    {I : Matrix (Fin d) (Fin d) ℝ} (hm : ScoreMoments μ f I)
    (e : Fin k ↪ Fin d) (hg : ∀ x i, g x i = f x (e i)) :
    ScoreMoments μ g (I.submatrix e e) := by
  have h := Held.scoreMoments_restrict hm (Held.includeCoordinates e)
    (Held.includeCoordinates_isometry e).injective
  have he : g = fun x ↦ (Held.includeCoordinates e).adjoint (f x) := by
    ext x i
    exact (hg x i).trans (Held.includeCoordinates_adjoint_apply e (f x) i).symm
  rw [he]
  rwa [Held.includeCoordinates_information] at h

namespace NIGLevyScore

def heldIndex : Fin 2 ↪ Fin 3 := (1 : Fin 3).succAboveEmb

noncomputable def heldScore (h x : ℝ) : EuclideanSpace ℝ (Fin 2) :=
  WithLp.toLp 2 ![shapeScore h 0 x, noiseScore h 0 x]

noncomputable def heldInformation (h : ℝ) := (information h).submatrix heldIndex heldIndex

theorem held_scoreMoments {h : ℝ} (hh : 0 < h) :
    ScoreMoments (law h 0) (heldScore h) (heldInformation h) := by
  apply restrict_coordinates (scoreMoments hh) heldIndex
  intro x i
  fin_cases i <;> rfl

end NIGLevyScore

namespace NIGContinuationIGScoreMoments

def heldIndex : Fin 3 ↪ Fin 4 := (2 : Fin 4).succAboveEmb

noncomputable def heldScore (h t x : ℝ) : EuclideanSpace ℝ (Fin 3) :=
  WithLp.toLp 2 ![shapeScore h t x, rateScore h t x, noiseScore h t x]

noncomputable def heldInformation (h t : ℝ) := (information h t).submatrix heldIndex heldIndex

theorem held_scoreMoments {h t : ℝ} (hh : 0 < h) (ht : 0 < t) :
    ScoreMoments (law h t) (heldScore h t) (heldInformation h t) := by
  apply restrict_coordinates (scoreMoments hh ht) heldIndex
  intro x i
  fin_cases i <;> rfl

end NIGContinuationIGScoreMoments
end Asymptotics
