module

public import UnivariateML.Family.Shape3GenGamma

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Generalized gamma fixed-location criterion and collapse. -/

@[expose] public section

namespace UnivariateML.J4GenGamma

open Set Filter Real
open scoped Topology

/-- Atlas gengamma / mu / criterion. The nonzero-residual
face comparison and zero-residual concentration hold on one chart. -/
theorem held_location {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) (μ : ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun p : ℝ × ℝ ↦ GenGammaTwoPoint.sampleLogLik x (μ, p.1, p.2)
    ((∃ p ∈ D, IsMaxOn L D p) ↔
    (∃ i, log (x i) ≠ μ) ∧
    ∃ p ∈ D,
      ((p.2 = 0 ∧ IsMaxOn (fun s ↦ L (s, 0)) (Ioi 0) p.1) ∨
        (p.2 ≠ 0 ∧ deriv (fun s ↦ L (s, p.2)) p.1 = 0 ∧
          deriv (fun q ↦ L (p.1, q)) p.2 = 0)) ∧
      ∀ ε, |ε| = 1 → ∀ a > 0, (∀ i, ε * (log (x i) - μ) ≤ 0) →
        log a + (∑ i : Fin n, (a * (ε * (log (x i) - μ)) - log (x i))) / n ≤ L p) ∧
    ((∀ i, log (x i) = μ) → ∀ Q,
      Tendsto (fun σ ↦ GenGammaTwoPoint.sampleLogLik x (μ, σ, Q)) (𝓝[>] 0) atTop) :=
  ⟨Shape3GenGamma.held_location_attains_iff hn x hx μ,
    (Shape3GenGamma.held_location_escape_classification hn x hx μ).1⟩

end UnivariateML.J4GenGamma
end
