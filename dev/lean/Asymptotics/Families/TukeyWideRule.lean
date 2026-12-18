module

public import Asymptotics.Families.TukeyWideAttain
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-!
# A common measurable Tukey lambda fit on the closed shape domain

At shape one the density jumps at the two endpoints, with the upper value
included. The moving support and the peak bound give joint upper
semicontinuity there. This yields a single data-only rule on each fixed
locally closed fitting set.

## Deviations

The rule gives a maximizer whenever a maximum exists. On samples without
attainment it returns a feasible point. It does not detect such samples,
or establish uniqueness.
-/

public section

open Filter Topology MeasureTheory Set

namespace Asymptotics.TukeyLambdaRegular

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- A continuous chart is enough. In particular the shape cap can be active. -/
theorem wide_chart_rule {f : F → V} {D : Set F}
    (hf : ContinuousOn f D) (hD : MapsTo f D wideDomain)
    (hc : IsLocallyClosed D) (hne : D.Nonempty) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → F, Measurable a ∧ ∀ x, a x ∈ D ∧
      ((∃ q ∈ D, IsMaxOn (fun z ↦ ∑ i, logE (x i) (f z)) D q) →
        IsMaxOn (fun z ↦ ∑ i, logE (x i) (f z)) D (a x)) := by
  let := hc.locallyCompactSpace
  have hσ : IsSigmaCompact D := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  apply exists_measurable_argmax_when_attained
    («F» := fun x : Fin n → ℝ ↦ fun z ↦ ∑ i, logE (x i) (f z)) hσ hne
  intro K hK _ _
  exact wide_chart_usc hf hD hK n

theorem wide_rule {S : Set V} (hS : S ⊆ wideDomain) (hc : IsLocallyClosed S)
    (hne : S.Nonempty) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → V, Measurable a ∧ ∀ x, a x ∈ S ∧
      ((∃ q ∈ S, IsMaxOn (fun z ↦ ∑ i, logE (x i) z) S q) →
        IsMaxOn (fun z ↦ ∑ i, logE (x i) z) S (a x)) :=
  wide_chart_rule (f := id) continuousOn_id hS hc hne n

theorem wide_slice_rule (p : V) (e : Fin k ↪ Fin 3) {S : Set V}
    (hS : S ⊆ wideDomain) (hc : IsLocallyClosed S) (hne : (slice e p ⁻¹' S).Nonempty) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → F, Measurable a ∧ ∀ x, a x ∈ slice e p ⁻¹' S ∧
      ((∃ q ∈ slice e p ⁻¹' S,
          IsMaxOn (fun z ↦ ∑ i, logE (x i) (slice e p z)) (slice e p ⁻¹' S) q) →
        IsMaxOn (fun z ↦ ∑ i, logE (x i) (slice e p z)) (slice e p ⁻¹' S) (a x)) := by
  have hf : Continuous (slice e p) :=
    (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _).continuous
  exact wide_chart_rule hf.continuousOn (fun _ hz ↦ hS hz) (hc.preimage hf) hne n

end Asymptotics.TukeyLambdaRegular
end
