module

public import UnivariateML.Family.StudentFaces
public import UnivariateML.Family.Student2MovingCollapse

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Half-Student fixed-endpoint criterion and collapse. -/

@[expose] public section

namespace UnivariateML.J4HalfT

open Set Filter Real
open scoped Topology

/-- Atlas ht / mu / criterion. A contact is unbounded;
without a contact a finite stationary fit must reach the half-normal height. -/
theorem held_endpoint {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n) (μ : ℝ)
    (hsupport : ∀ i, μ ≤ x i) :
    let D := (Ioi (0 : ℝ)) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ SkewLSHalfT.likelihood x μ p.1 p.2
    ((∃ p ∈ D, IsMaxOn L D p) ↔
      (∀ i, x i ≠ μ) ∧ ∃ ν > 0, ∃ s > 0,
        TDist.scaleScore x μ ν s = 0 ∧
        HasDerivAt (fun v ↦ SkewLSHalfT.likelihood x μ v s) 0 ν ∧
        SkewLSHalfT.normalFace x μ ≤ SkewLSHalfT.likelihood x μ ν s) ∧
    ((∃ i, x i = μ) → ¬ BddAbove (L '' D)) := ⟨StudentFaces.half_held_endpoint_criterion x hn μ,
    (Student2MovingCollapse.half_held_endpoint_failure.{0, 0, 0, 0, 0} x hn μ hsupport).1.mpr⟩

end UnivariateML.J4HalfT
end
