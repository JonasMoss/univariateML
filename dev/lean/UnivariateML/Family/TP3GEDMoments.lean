module

public import UnivariateML.Family.SG3Uniform

@[expose] public section

/-! Held mean and standard deviation for GED, in the zero-skew chart. -/

namespace UnivariateML.TP3GEDMoments

open Set Filter Real
open scoped Topology

/-- With both moments held, the GED estimate exists off exact contact. At
contact the finite-shape likelihood must reach the contact-penalized trace. -/
theorem criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let F := SG3Uniform.heldMomentsHeight x μ σ 0
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    (∃ t ∈ E, IsMaxOn F E t) ↔
      (∀ i, |x i-μ| < r) ∨ (∃ i, r < |x i-μ|) ∨
        ((∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧
          ∃ t ∈ E, SG3Uniform.uniformHeight x μ σ ≤ F t) :=
  SG3Uniform.heldMoments_criterion hn x μ hσ (by norm_num)

/-- Failure with both moments held forces exact contact and gives the
contact-penalized trace as the supremum. -/
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ)
    {σ : ℝ} (hσ : 0 < σ) :
    let F := SG3Uniform.heldMomentsHeight x μ σ 0
    let E := Ioc (0 : ℝ) 1
    let r := sqrt 3 * σ
    let H := SG3Uniform.uniformHeight x μ σ
    (¬ ∃ t ∈ E, IsMaxOn F E t) →
      (∀ i, |x i-μ| ≤ r) ∧ (∃ i, |x i-μ| = r) ∧ sSup (F '' E) = H ∧
        ∀ (t : ℕ → ℝ) (b : ℝ), (∀ᶠ i in atTop, t i ∈ E) →
          Tendsto t atTop (𝓝 b) → Tendsto (F ∘ t) atTop (𝓝 H) → b = 0 :=
  SG3Uniform.heldMoments_failure hn x μ hσ (by norm_num)

end UnivariateML.TP3GEDMoments

end
