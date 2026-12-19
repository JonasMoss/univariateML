module

public import Asymptotics.Families.GenBetaRidgeLikelihood
public import Asymptotics.Families.GenBetaRidgeInformation
public import Asymptotics.Families.GenBetaRidgeScale
public import Asymptotics.Families.GenBetaRidgeProfile
public import Asymptotics.Families.GenBetaRidgePartition

set_option linter.style.header false

/-! # Uniform profile approximation on the central range

The two coordinates are the rate and upper shape, scaled at the
trial power. Their linear coefficients are the common exponential
score and the moving shape score. The error is independent of the
sample values and uniform in the central range of powers.

## Deviations

The radius must be small compared with both score scales. No
probabilistic bound on the scores is used in the expansion.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal
variable {n : ℕ} {a R δ C ε : ℝ}

theorem expansion_scales {ρ : ℝ} (x : Fin n → ℝ) (hC : 0 < C) (hB : MixedBound C)
    (h : Scales n a δ ρ) (hR : 1 ≤ R) (hs : R * δ ≤ 1 / 2) (hr : ρ ≤ R * δ)
    (z : ℝ × ℝ) (hz : z ∈ box R) :
    |localGain x a z.1 z.2 - quad (bulk x) (scan x a) z.1 z.2| ≤ tolerance C R δ := by
  have hv : |z.1| ≤ R := abs_le.mpr hz.1
  have hw : |z.2| ≤ R := abs_le.mpr hz.2
  have hl := scaled_log h hs hv
  have hp := partition_on_box info_pos hC hB h hR hs hr hv hw
  dsimp only at hp
  let u := z.1 / sqrt n
  let t := z.2 / sqrt (n * info / a)
  have he : localGain x a z.1 z.2 - quad (bulk x) (scan x a) z.1 z.2 =
      (n * (log (1 + u) - u) + z.1^2 / 2) +
      (n * (partition ((1 + u) * (1 / a)) (1 + t) - t * center (1 / a)) + z.2^2 / 2) := by
    rw [localGain, gain_split, quad, bulk, scan]
    unfold u t
    ring
  rw [he]
  exact (abs_add_le _ _).trans ((add_le_add hl hp).trans_eq (by unfold tolerance; ring))

theorem expansion_bound (x : Fin n → ℝ) (hC : 0 < C) (hB : MixedBound C)
    (h : Central n a δ) (hR : 1 ≤ R) (hs : R * δ ≤ 1 / 2)
    (z : ℝ × ℝ) (hz : z ∈ box R) :
    |localGain x a z.1 z.2 - quad (bulk x) (scan x a) z.1 z.2| ≤ tolerance C R δ :=
  expansion_scales x hC hB h hR hs (le_mul_of_one_le_left h.small.le hR) z hz

theorem uniform_expansion :
    ∃ C > (0 : ℝ), ∀ {n : ℕ} (x : Fin n → ℝ) {a R δ : ℝ},
      Central n a δ → 1 ≤ R → R * δ ≤ 1 / 2 →
      ∀ z ∈ box R, |localGain x a z.1 z.2 - quad (bulk x) (scan x a) z.1 z.2| ≤
        tolerance C R δ := by
  obtain ⟨C, hC, hB⟩ := partition_bound
  exact ⟨C, hC, fun {_} x {_ _ _} h hR hs ↦ expansion_bound x hC hB h hR hs⟩

end
end Asymptotics.GenBetaRidge
end
