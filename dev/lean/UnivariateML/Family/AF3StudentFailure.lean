module

public import UnivariateML.Family.AF3StudentTriple

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Exhaustion, nonattainment and the exact two-level classification. -/

@[expose] public section

namespace UnivariateML.AF3StudentFailure

open Real Set Filter SS3AllFree AF3StudentTriple
open scoped Topology

/-- The unrestricted failure criterion, including the simultaneous collapse path
at critical extreme atoms and all three two-level regimes. -/
theorem allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let V := objective x '' domain
    let F := {B | boundaryValue x hn B}
    let A := ∃ p ∈ domain, IsMaxOn (objective x) domain p
    ((¬ BddAbove V) ↔ ∃ y, TDist.exponent x y 2 < 0) ∧
    ((∀ y, 0 ≤ TDist.exponent x y 2) →
      SS3Sequence.Exhausts domain (objective x) (boundaryValue x hn) ∧
      IsLUB F (sSup F) ∧ ((¬ A) ↔ IsLUB V (sSup F) ∧
        ∀ p ∈ domain, objective x p < sSup F)) ∧
    (∀ y (left : Bool), (if left then ∀ i, x i ≤ y else ∀ i, y ≤ x i) →
      TDist.exponent x y 2 = 0 →
      let B := exp (-3 * ∑ i ∈ Finset.univ.filter (fun i ↦ x i ≠ y), log |x i - y|)
      (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
      Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
      IsLUB V B ∧ ∀ p ∈ domain, objective x p < B) ∧
    (∀ l r, l < r → (∀ i, x i = l ∨ x i = r) →
      let m := min (TDist.multiplicity x l) (TDist.multiplicity x r)
      let d := r - l
      let h := min (TDist.multiplicity x l : ℝ) (TDist.multiplicity x r : ℝ) / n
      let B₂ := exp ((n : ℝ) * AF3StudentCritical.profiledHalf h d 2)
      let Bn := exp ((n : ℝ) * (log 2 - log (2 * π) / 2 - log d - (log h + 1) / 2))
      ((¬ BddAbove V) ↔ 3 * m < n) ∧ (¬ A) ∧
      (3 * m = n →
        let left := decide (TDist.multiplicity x l ≤ TDist.multiplicity x r)
        let y := if left then r else l
        let B := d⁻¹ ^ n
        (∀ᶠ t in atTop, collapsePath y left t ∈ domain) ∧
        Tendsto (fun t ↦ objective x (collapsePath y left t)) atTop (𝓝 B) ∧
        IsLUB V B ∧ ∀ p ∈ domain, objective x p < B) ∧
      (n < 3 * m → IsLUB V (max B₂ Bn) ∧
        (∀ p ∈ domain, objective x p < max B₂ Bn) ∧
        (IsLUB V B₂ ↔ Bn ≤ B₂) ∧ (IsLUB V Bn ↔ B₂ ≤ Bn))) := by
  intro V F A
  obtain ⟨hdiv, henv⟩ := envelope_failure x hn
  refine ⟨hdiv, fun h ↦ ⟨exhausts x hn h, henv h⟩, critical_extreme_collapse hn x, ?_⟩
  intro l r hlr hx m d h B₂ Bn
  obtain ⟨hdiv₂, hno⟩ := AF3StudentTwoLevel.two_level_nonattainment hn x hlr hx
  exact ⟨hdiv₂, hno, critical_two_level hn x hlr hx, AF3StudentTwoLevel.above_one_third hn x hlr hx⟩

end UnivariateML.AF3StudentFailure
end
