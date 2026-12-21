module

public import UnivariateML.Family.AE17BBinomConcave
public import UnivariateML.Family.AE17BBinomMono

set_option linter.style.header false

/-!
# Uniqueness of the beta-binomial fit at a held size

For every size `N ≥ 2` and every nonempty compatible count sample, an attained maximum over both
positive shapes is attained at exactly one pair. No further hypothesis is needed.

This joins `AE17BBinomSize` (uniqueness from the curvature inequality at stationary points),
`AE17BBinomMono` (that inequality from the two halves of the interpolation lemma, and the
monotone half) and `AE17BBinomConcave` (the concave half). The written proof is
`dev/research/evaluations/2026-12-13-bbinom-uniqueness.md`.
-/

@[expose] public section

open Set

namespace UnivariateML.AE17BBinomSizeUnique

open BetaBinomial

variable {n N : ℕ}

/-- The curvature inequality holds at every stationary shape pair. -/
theorem stationaryCurvature (hN : 2 ≤ N) (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ N) :
    AE17BBinomSize.StationaryCurvature N x :=
  AE17BBinomMono.stationaryCurvature AE17BBinomConcave.concaveHalf hN hn x hx

/-- At a held size of at least two, the beta-binomial maximum is attained exactly when there is
one and only one maximizing shape pair. -/
theorem attained_iff_existsUnique (hN : 2 ≤ N) (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ N) :
    let L := fun q : ℝ × ℝ ↦ logLik N x q.1 q.2
    (∃ q ∈ domain, IsMaxOn L domain q) ↔ ∃! q, q ∈ domain ∧ IsMaxOn L domain q :=
  AE17BBinomMono.attained_iff_existsUnique AE17BBinomConcave.concaveHalf hN hn x hx

end UnivariateML.AE17BBinomSizeUnique
