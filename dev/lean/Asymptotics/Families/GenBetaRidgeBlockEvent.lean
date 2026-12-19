module

public import Asymptotics.Families.GenBetaRidgeJointTail
public import Asymptotics.Families.GenBetaRidgeGridLaw

set_option linter.style.header false

/-! # Signed Gaussian block events

The index of an excursion records both its sign and its grid point.

## Deviations

Time is measured on the log scale. A subgrid may repeat points.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

abbrev blockLaw {J : Type*} [Fintype J] (t : J → ℝ) := gridGaussian (fun j ↦ exp (t j))

def hit {J K : Type*} (f : K → J) (σ u : ℝ) := {x : J → ℝ | ∃ j, u < σ * x (f j)}

def exceed {J S : Type*} (σ : S → ℝ) (u : ℝ) := {x : J → ℝ | ∃ s j, u < σ s * x j}

def blockProb {J S : Type*} [Fintype J] (t : J → ℝ) (σ : S → ℝ) (u : ℝ) :=
  (blockLaw t).real (exceed (J := J) σ u)

end
end Asymptotics.GenBetaRidge
end
