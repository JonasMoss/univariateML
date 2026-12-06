module

public import Asymptotics.Families.DiscreteUniformCells

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open UnivariateML.DiscreteUniform

namespace Asymptotics.DiscreteUniformCells

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- At a singleton truth recovery holds at *every* positive sample size,
not merely eventually. The three maximizers are unique. -/
theorem singleton_exact (a : ℤ)
    (s : IIDSample P (Measure.dirac a)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, ∀ _hn : 0 < n,
      let x : Fin n → ℤ := fun i ↦ s.obs i ω
      (∀ p : ℤ × ℤ,
        IsMaxOn (fun q : ℤ × ℤ ↦ likelihood x q.1 q.2) univ p ↔ p = (a,a)) ∧
      (∀ v : ℤ, IsMaxOn (likelihood x a) univ v ↔ v = a) ∧
      (∀ u : ℤ, IsMaxOn (fun j ↦ likelihood x j a) univ u ↔ u = a) := by
  have h : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω = a := by
    rw [ae_all_iff]
    intro i
    apply ((s.law i).ae_iff (p := fun z ↦ z = a) (by fun_prop)).mpr
    simp
  filter_upwards [h] with ω hw
  intro n hn
  let x : Fin n → ℤ := fun i ↦ s.obs i ω
  have hx : ∀ i, x i = a := fun i ↦ hw i
  have hi : Finset.univ.image x = {a} := by
    ext z
    simp only [Finset.mem_image, Finset.mem_univ, true_and, Finset.mem_singleton]
    constructor
    · rintro ⟨i, rfl⟩
      exact hx i
    · rintro rfl
      exact ⟨⟨0,hn⟩, hx _⟩
  have hmin : sampleMin x hn = a := by
    unfold sampleMin
    generalize_proofs hne
    revert hne
    rw [hi]
    intro _
    simp
  have hmax : sampleMax x hn = a := by
    unfold sampleMax
    generalize_proofs hne
    revert hne
    rw [hi]
    intro _
    simp
  exact ⟨fun p ↦ by rw [joint_maximizer x hn, hmin, hmax],
    fun v ↦ by rw [held_lower_maximizer x hn (by rw [hmin]), hmax],
    fun u ↦ by rw [held_upper_maximizer x hn (by rw [hmax]), hmin]⟩

end Asymptotics.DiscreteUniformCells
end
