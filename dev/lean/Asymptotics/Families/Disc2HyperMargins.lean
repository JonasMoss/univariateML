module

public import Asymptotics.Families.HyperBinomialMarginRecovery
public import Asymptotics.Families.HypergeometricCells3

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped unitInterval

namespace Asymptotics.Disc2HyperMargins

open HypergeometricCells

/-- The two labelled held-margin models are identical as sets of laws. -/
theorem held_models_eq (d : ℕ) :
    {q : ProbabilityMeasure ℕ | ∃ (N : ℕ) (K D : Fin (N+1)), D.val=d ∧ q=law N K D} =
    {q : ProbabilityMeasure ℕ | ∃ (N : ℕ) (K D : Fin (N+1)), K.val=d ∧ q=law N K D} := by
  ext q
  constructor <;> rintro ⟨N,K,D,h,rfl⟩
  · exact ⟨N,D,K,h,law_swap N K D⟩
  · exact ⟨N,D,K,h,law_swap N K D⟩

/-- The correct recovered integer is the smaller margin, not the
labelled draw count. Either orientation gives the same likelihood. -/
theorem finite_margin_quotient {N d : ℕ} (K D : Fin (N+1))
    (h : min K.val D.val=d) :
    ∃ K' D' : Fin (N+1), D'.val=d ∧ K'.val=max K.val D.val ∧
      law N K D=law N K' D' := by
  rcases le_total K.val D.val with hh|hh
  · exact ⟨D,K,by simpa [min_eq_left hh] using h,(max_eq_right hh).symm,law_swap N K D⟩
  · exact ⟨K,D,by simpa [min_eq_right hh] using h,(max_eq_left hh).symm,rfl⟩

/-- No finite urn can maximize a model containing the binomial truth
with the wrong smaller margin, eventually almost surely. -/
theorem eventual_finite_reduction {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (d : ℕ) (hd : 0<d) (p : I) (hp : (p:ℝ)∈Ioo 0 1)
    (s : IIDSample P (binomial d p))
    (C : Set (ProbabilityMeasure ℕ))
    (hC : (⟨binomial d p,inferInstance⟩ : ProbabilityMeasure ℕ)∈C) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ N (K D : Fin (N+1)),
      IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) C (law N K D) →
      ∃ K' D' : Fin (N+1), D'.val=d ∧ K'.val=max K.val D.val ∧ law N K D=law N K' D' := by
  filter_upwards [HyperBinomialMarginRecovery.wrong_margin_excluded d hd p hp s] with w hw
  filter_upwards [hw] with n hn
  intro N K D hm
  apply finite_margin_quotient
  by_contra h
  exact (not_lt_of_ge (hm hC)) (hn N K D h)

#print axioms held_models_eq
#print axioms eventual_finite_reduction

end Asymptotics.Disc2HyperMargins
end
