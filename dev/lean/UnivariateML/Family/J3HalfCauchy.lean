module

public import UnivariateML.Family.Misc

set_option linter.style.header false

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.J3HalfCauchy

open HalfCauchy

variable {n : ℕ}

/-- Atlas hcauchy, all free, failure: half multiplicity at the minimum gives a
strictly unattained finite supremum, and majority multiplicity gives divergence. -/
theorem joint_failure (hn : 0 < n) (x : Fin n → ℝ) {m : ℝ}
    (hmin : ∀ i, m ≤ x i) (hm : ∃ j, x j = m) :
    let L := fun p : ℝ × ℝ ↦ logLik x p.1 p.2
    let c := Cauchy.collapseValue x m + (n : ℝ) * log 2
    (2 * Cauchy.multiplicity x m = n →
      Tendsto (logLik x m) (𝓝[>] 0) (𝓝 c) ∧
        (∀ p ∈ domain x, L p < c) ∧ sSup (L '' domain x) = c) ∧
    (n < 2 * Cauchy.multiplicity x m →
      Tendsto (logLik x m) (𝓝[>] 0) atTop ∧ ¬ BddAbove (L '' domain x)) :=
  ⟨joint_half_collapse hn x hmin hm,
    fun h ↦ ⟨majority_collapse x h, joint_majority_unbounded x hmin h⟩⟩

/-- Atlas hcauchy, mu, failure: the held endpoint has a finite, strictly
unattained supremum at half multiplicity and divergence at majority multiplicity. -/
theorem held_endpoint_failure (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    (_hx : ∀ i, μ ≤ x i) :
    let c := Cauchy.collapseValue x μ + (n : ℝ) * log 2
    (2 * Cauchy.multiplicity x μ = n →
      Tendsto (logLik x μ) (𝓝[>] 0) (𝓝 c) ∧
        (∀ σ > 0, logLik x μ σ < c) ∧ sSup (logLik x μ '' Ioi 0) = c) ∧
    (n < 2 * Cauchy.multiplicity x μ → Tendsto (logLik x μ) (𝓝[>] 0) atTop) :=
  ⟨half_collapse hn x, majority_collapse x⟩

/-- Atlas hcauchy, all free, uniqueness: on the attained regime the unique pair
uses the sample minimum and the held-endpoint scale winner. -/
theorem joint_unique (hn : 0 < n) (x : Fin n → ℝ) {m : ℝ}
    (hmin : ∀ i, m ≤ x i) (hm : ∃ j, x j = m) :
    ((∃! p, p ∈ domain x ∧ IsMaxOn (fun q ↦ logLik x q.1 q.2) (domain x) p) ↔
      2 * Cauchy.multiplicity x m < n) ∧
    (∀ p ∈ domain x, IsMaxOn (fun q ↦ logLik x q.1 q.2) (domain x) p ↔
      p.1 = m ∧ IsMaxOn (logLik x m) (Ioi 0) p.2) :=
  ⟨joint_iff hn x hmin hm, fun _ hp ↦ joint_argmax x hmin hm hp⟩

end UnivariateML.J3HalfCauchy

end
