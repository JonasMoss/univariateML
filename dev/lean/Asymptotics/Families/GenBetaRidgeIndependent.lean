module

public import Asymptotics.Families.GenBetaRidgeBlockEvent

set_option linter.style.header false

/-! # Excursions in independent Gaussian blocks

The event that every signed coordinate stays below or at the threshold
is a product of complements of the single-block excursion event.

## Deviations

Independence holds under this product law only.
-/

@[expose] public section
open MeasureTheory
namespace Asymptotics.GenBetaRidge

variable {J S : Type*}

def noHit (m : ℕ) (σ : S → ℝ) (u : ℝ) :=
  {x : Fin m → J → ℝ | ∀ i s j, σ s * x i j ≤ u}

theorem exceed_measurable [Countable J] [Countable S] (σ : S → ℝ) (u : ℝ) :
    MeasurableSet (exceed (J := J) σ u) := by
  simp_rw [exceed, Set.ofPred_exists]
  exact MeasurableSet.iUnion fun s ↦ MeasurableSet.iUnion fun j ↦
    measurableSet_lt measurable_const (by fun_prop)

theorem noHit_eq (m : ℕ) (σ : S → ℝ) (u : ℝ) :
    noHit (J := J) m σ u = Set.univ.pi (fun _ : Fin m ↦ (exceed σ u)ᶜ) := by
  ext x
  simp [noHit, Set.mem_pi, exceed]

theorem noHit_measurable [Countable J] [Countable S] (m : ℕ) (σ : S → ℝ) (u : ℝ) :
    MeasurableSet (noHit (J := J) m σ u) := by
  rw [noHit_eq]
  exact MeasurableSet.univ_pi fun _ ↦ (exceed_measurable σ u).compl

theorem independent_prob [Fintype J] [Countable S] (t : J → ℝ) (m : ℕ) (σ : S → ℝ) (u : ℝ) :
    (Measure.pi (fun _ : Fin m ↦ blockLaw t)).real (noHit (J := J) m σ u) =
      (1 - blockProb t σ u) ^ m := by
  rw [noHit_eq, Measure.real, Measure.pi_pi, Finset.prod_const, Finset.card_univ,
    Fintype.card_fin, ENNReal.toReal_pow, ← Measure.real, measureReal_compl (exceed_measurable σ u),
    probReal_univ]
  rfl

end Asymptotics.GenBetaRidge
end
