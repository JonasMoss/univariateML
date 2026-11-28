module

public import UnivariateML.Family.TwoPiece2Normal

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! The minimizing endpoint modes and their translated half-normal limits. -/

@[expose] public section

namespace UnivariateML.J4SNorm

open Set Filter Real
open scoped Topology

open TwoPieceNormal

/-- Atlas snorm / all free / failure. Endpoint-only profile
minima yield the corresponding half-normal supremum; constants are unbounded. -/
theorem all_free {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (¬ LocationScale.Nonconstant x → ¬ BddAbove (allFreeValues x)) ∧
    (LocationScale.Nonconstant x →
      (¬ ∃ c : ℝ, (∃ i, x i < c) ∧ (∃ j, c < x j) ∧
        IsMinOn (modeProfile x) univ c) →
      ∃ (i : Fin n) (left : Bool),
        (if left then ∀ j, x j ≤ x i else ∀ j, x i ≤ x j) ∧
        IsMinOn (modeProfile x) univ (x i) ∧
        IsLUB (allFreeValues x) (halfLogLik x (x i) (sqrt (endpointSquares x (x i) / n)))) ∧
    (LocationScale.Nonconstant x → ∀ (c : ℝ) (left : Bool),
      (if left then ∀ j, x j ≤ c else ∀ j, c ≤ x j) →
      let b := sqrt (endpointSquares x c / n)
      Tendsto (fun w ↦ heldSkew x w (c,b)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfLogLik x c b)) ∧
      (IsLUB (allFreeValues x) (halfLogLik x c b) ↔ IsMinOn (modeProfile x) univ c)) := by
  refine ⟨(TwoPiece2Normal.allFree_failure hn x).1, ?_, allFree_halfFace hn⟩
  intro hx hmiss
  obtain ⟨i, left, hs, hL⟩ := allFree_endpoint_only hn hx hmiss
  exact ⟨i, left, hs, (allFree_halfFace hn hx (x i) left hs).2.mp hL, hL⟩

end UnivariateML.J4SNorm
end
