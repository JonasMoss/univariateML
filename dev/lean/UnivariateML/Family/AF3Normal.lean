module

public import UnivariateML.Family.TwoPiece2Normal

@[expose] public section

namespace UnivariateML.AF3Normal

open Set Filter Real TwoPieceNormal
open scoped Topology

/-- Endpoint-only minimizers give the joint supremum along the corresponding
half-normal paths. Constant data diverge with equal shrinking side widths. -/
theorem allFree_failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    (¬ LocationScale.Nonconstant x →
      ¬ BddAbove (allFreeValues x) ∧
      ∃ i : Fin n, Tendsto (fun u : ℝ ↦
        logLik x (x i) ((1 / 2) / u) ((1 / 2) / u)) atTop atTop) ∧
    (LocationScale.Nonconstant x →
      (¬ ∃ c : ℝ, (∃ i, x i < c) ∧ (∃ j, c < x j) ∧
        IsMinOn (modeProfile x) univ c) →
      (¬ ∃ L, IsGreatest (allFreeValues x) L) ∧
      ∃ (i : Fin n) (left : Bool),
        (if left then ∀ j, x j ≤ x i else ∀ j, x i ≤ x j) ∧
        IsMinOn (modeProfile x) univ (x i)) ∧
    (LocationScale.Nonconstant x → ∀ (c : ℝ) (left : Bool),
      (if left then ∀ j, x j ≤ c else ∀ j, c ≤ x j) →
      let b := sqrt (endpointSquares x c / n)
      Tendsto (fun w ↦ heldSkew x w (c,b)) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfLogLik x c b)) ∧
      (IsLUB (allFreeValues x) (halfLogLik x c b) ↔ IsMinOn (modeProfile x) univ c)) := by
  refine ⟨?_, ?_, allFree_halfFace hn⟩
  · intro hx
    let i : Fin n := ⟨0, hn⟩
    refine ⟨(TwoPiece2Normal.allFree_failure hn x).1 hx, i, ?_⟩
    have he (j : Fin n) : x j = x i := not_ne_iff.mp (fun h ↦ hx ⟨j, i, h⟩)
    simpa only [show (1 : ℝ) - 1 / 2 = 1 / 2 by norm_num] using
      heldSkew_collapse hn (1 / 2) he
  · intro hx hmiss
    constructor
    · rintro ⟨L, ⟨c, w, s, hw, hs, rfl⟩, hmax⟩
      exact hmiss ((allFree_exists_iff hn x).mp
        ⟨c, w, s, hw, hs, fun d v t hv ht ↦ hmax ⟨d, v, t, hv, ht, rfl⟩⟩)
    · obtain ⟨i, left, hs, hL⟩ := allFree_endpoint_only hn hx hmiss
      exact ⟨i, left, hs, (allFree_halfFace hn hx (x i) left hs).2.mp hL⟩

end UnivariateML.AF3Normal
end
