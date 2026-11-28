module

public import UnivariateML.Family.J3GPD

set_option linter.style.header false

@[expose] public section

open Set Filter UnivariateML.GPD UnivariateML.LocScaleGPD
open scoped Topology

namespace UnivariateML.MC1GPD

/-- On the compatible fitted branch, all-zero excesses and negative
collapse exponents give divergence. The zero exponent gives a finite,
unattained height. These cases exhaust failure on this branch. -/
theorem held_location_shape_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {ξ : ℝ} (hξ : -1 ≤ ξ) :
    let D := scaleDomain y ξ
    let f := fun σ ↦ logLik y σ ξ
    let A := collapseExponent y ξ
    let H := ∑ i, if y i = 0 then (0 : ℝ) else -(1 + 1 / ξ) * Real.log (ξ * y i)
    ((∃ i, y i < 0) → D = ∅) ∧
    ((∀ i, 0 ≤ y i) →
    ((¬ ∃ σ ∈ D, IsMaxOn f D σ) ↔
      (∀ i, y i = 0) ∨ ((∃ i, 0 < y i) ∧ 0 < ξ ∧ A ≤ 0)) ∧
    ((∀ i, y i = 0) → (∀ σ > 0, σ ∈ D) ∧ Tendsto f (𝓝[>] 0) atTop) ∧
    ((∃ i, 0 < y i) → 0 < ξ → A = 0 →
      Tendsto f (𝓝[>] 0) (𝓝 H) ∧ IsLUB (f '' D) H ∧ ∀ σ ∈ D, f σ < H) ∧
    ((∃ i, 0 < y i) → 0 < ξ → A < 0 → Tendsto f (𝓝[>] 0) atTop)) := by
  dsimp only
  refine ⟨?_, ?_⟩
  · rintro ⟨i,hi⟩
    exact eq_empty_iff_forall_notMem.mpr fun s hs ↦ hi.not_ge (hs.2 i).1
  intro hy
  obtain ⟨hz, hc, hd⟩ := J3GPD.held_shape_failure hn y hy ξ
  refine ⟨?_, hz, hc, fun _ ↦ hd⟩
  have h := (J3GPD.held_shape hn y hξ).1
  change (∃ σ ∈ scaleDomain y ξ, IsMaxOn (fun s ↦ logLik y s ξ) (scaleDomain y ξ) σ) ↔
    _ at h
  rw [h, and_iff_right hy]
  by_cases hp : ∃ i, 0 < y i
  · have hnz : ¬ ∀ i, y i = 0 := fun he ↦ by
      obtain ⟨i, hi⟩ := hp
      exact hi.ne' (he i)
    simp only [hp, true_and, hnz, false_or, not_or, not_le, not_lt]
  · have hz' : ∀ i, y i = 0 := fun i ↦
      (le_of_not_gt fun hi ↦ hp ⟨i, hi⟩).antisymm (hy i)
    simp [hz']

end UnivariateML.MC1GPD

end
