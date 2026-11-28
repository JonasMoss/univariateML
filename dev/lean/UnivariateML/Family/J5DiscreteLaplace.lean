module

public import UnivariateML.Family.Discrete2

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.DiscreteLaplace

/-- Atlas discrete Laplace, all free, uniqueness. On nonconstant data the
argmax is all integer medians with one common scale, and it is a singleton
exactly when the median interval is a singleton. Constants have empty argmax. -/
theorem j5_joint_argmax {n : ℕ} (hn : 0 < n) (x : Fin n → ℤ) :
    let y := fun i ↦ (x i : ℝ)
    let vary := ∃ i j, x i ≠ x j
    (∀ p ∈ domain, IsMaxOn (jointLogLik x) domain p ↔
      vary ∧ (p.1 : ℝ) ∈ Laplace.medianSet y hn ∧ p.2 = scale (deviation x p.1)) ∧
    (∀ μ ν : ℤ, (μ : ℝ) ∈ Laplace.medianSet y hn →
      (ν : ℝ) ∈ Laplace.medianSet y hn → scale (deviation x μ) = scale (deviation x ν)) ∧
    ((∃! p, p ∈ domain ∧ IsMaxOn (jointLogLik x) domain p) ↔
      vary ∧ Laplace.lowerMedian y hn = Laplace.upperMedian y hn) := by
  intro y vary
  have hvar {p : ℤ × ℝ} (hp : p ∈ domain) (hm : IsMaxOn (jointLogLik x) domain p) :
      vary := (joint_exists_iff hn x).mp ⟨p, hp, hm⟩
  refine ⟨?_, fun _ _ ↦ median_scale_eq hn, ?_⟩
  · intro p hp
    exact ⟨fun h ↦ ⟨hvar hp h, (joint hn (hvar hp h) hp).mp h⟩,
      fun ⟨hv, hm⟩ ↦ (joint hn hv hp).mpr hm⟩
  · constructor
    · intro h
      obtain ⟨p, hp, hm⟩ := h.exists
      exact ⟨hvar hp hm, (joint_unique_iff hn (hvar hp hm)).mp h⟩
    · rintro ⟨hv, hm⟩
      exact (joint_unique_iff hn hv).mpr hm

end UnivariateML.DiscreteLaplace

end
