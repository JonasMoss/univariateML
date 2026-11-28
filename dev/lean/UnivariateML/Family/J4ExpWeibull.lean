module

public import UnivariateML.Family.Shape2ExpWeibull

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Joined fixed-shape exponentiated Weibull criterion. -/

@[expose] public section

namespace UnivariateML.J4ExpWeibull

open Set Filter Real
open scoped Topology

open Shape2ExpWeibull ShapeFacesExpWeibull

/-- Atlas expweibull / shape / criterion.
The positive nonconstant branch attains and the constant branch diverges. -/
theorem held_shape {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {b : ℝ} (hb : 0 < b) :
    ((∃ p ∈ Weibull.domain,
      IsMaxOn (fun q : ℝ × ℝ ↦ logLik x b q.1 q.2) Weibull.domain p) ↔
      ∃ i j, x i ≠ x j) ∧
    (∀ c, (∀ i, x i = c) →
      Tendsto (fun t ↦ logLik x b (c * exp (-log t / b)) (exp t)) atTop atTop) := by
  refine ⟨held_shape_attains_iff hn hx hb, ?_⟩
  intro c he
  let i : Fin n := ⟨0, hn⟩
  have hc : 0 < c := he i ▸ hx i
  rw [show x = fun _ ↦ c from funext he]
  exact held_shape_constant_concentration hn hc hb

end UnivariateML.J4ExpWeibull
end
