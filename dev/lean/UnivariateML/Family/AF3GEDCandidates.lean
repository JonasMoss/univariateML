module

public import UnivariateML.Family.SG4FixedMomentsShape

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Held SGED moments and shape. -/

@[expose] public section

namespace UnivariateML.AF3GEDCandidates

open Set SG3FixedMoments SG4FixedMomentsShape

/-- The finite maximizers, the exact reciprocal pair, and the reduction of
candidate finiteness to the off-knot score roots. -/
theorem fixed_moments_candidates {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    let I := Ioo (-1 : ℝ) 1
    let H := height x μ p σ
    let C := candidates x μ p σ
    let K := {z ∈ I | ∃ i, join μ p σ z = x i}
    let R := rightHalfHeight x μ p σ
    let L := rightHalfHeight (fun i ↦ -x i) (-μ) p σ
    (∀ z, (z ∈ I ∧ IsMaxOn H I z) ↔
      z ∈ C ∧ R ≤ H z ∧ L ≤ H z ∧ IsMaxOn H C z) ∧
    K.Finite ∧
    (C.Finite ↔ {z ∈ I | (∀ i, join μ p σ z ≠ x i) ∧ deriv H z = 0}.Finite) ∧
    (let sample : Fin 2 → ℝ := fun i ↦ if i = 0 then -11/10 else 11/10
     ∃ a ∈ Ioo (0 : ℝ) 1, ∀ z ∈ I,
       IsMaxOn (height sample 0 1 1) I z ↔ z = a ∨ z = -a) := by
  classical
  intro I H C K R L
  have hK : K.Finite := join_knots_finite x μ hp hσ
  refine ⟨maximizing_candidates x μ hp hσ, hK, ?_, exact_reciprocal_pair⟩
  constructor
  · intro h
    exact h.subset fun z hz ↦ ⟨hz.1, Or.inr hz.2.2⟩
  · intro h
    apply (hK.union h).subset
    intro z hz
    by_cases hk : ∃ i, join μ p σ z = x i
    · exact Or.inl ⟨hz.1, hk⟩
    · exact Or.inr ⟨hz.1, fun i hi ↦ hk ⟨i, hi⟩, hz.2.resolve_left hk⟩

end UnivariateML.AF3GEDCandidates
end
