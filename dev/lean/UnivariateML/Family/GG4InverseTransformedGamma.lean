module

public import UnivariateML.Family.GG4TransformedGamma

set_option linter.style.header false

/-! # Reciprocity and the all-free inverse-transformed-gamma criterion. -/

@[expose] public section

open Real Set

namespace UnivariateML.GG4InverseTransformedGamma

noncomputable section

variable {n : ℕ}

/-- A stationary inverse-transformed-gamma power with its nuisance optimum. -/
def Stationary (x : Fin n → ℝ) (p : ℝ) : Prop :=
  0 < p ∧ ∃ k > 0, ∃ a > 0,
    (∀ k' > 0, ∀ a' > 0, InverseTransformedGamma.logLik x k' p a' ≤
      InverseTransformedGamma.logLik x k p a) ∧
    HasDerivAt (fun t ↦ InverseTransformedGamma.logLik x k t a) 0 p

/-- Reciprocating the sample preserves all stationary powers,
with the fitted scale reciprocated. -/
theorem stationary_iff_reciprocal (x : Fin n → ℝ) (p : ℝ) :
    Stationary x p ↔ GG4TransformedGamma.Stationary (InverseTransformedGamma.reciprocal x) p := by
  constructor
  · rintro ⟨hp, k, hk, a, ha, hm, hd⟩
    refine ⟨hp, k, hk, a⁻¹, inv_pos.mpr ha, ?_, ?_⟩
    · intro b hb c hc
      have h := hm b hb c⁻¹ (inv_pos.mpr hc)
      simp only [InverseTransformedGamma.logLik_reciprocal, inv_inv, add_le_add_iff_right] at h
      exact h
    · have h := hd.sub_const (-2 * Gamma.avgLog x)
      simpa only [InverseTransformedGamma.logLik_reciprocal, add_sub_cancel_right] using h
  · rintro ⟨hp, k, hk, a, ha, hm, hd⟩
    refine ⟨hp, k, hk, a⁻¹, inv_pos.mpr ha, ?_, ?_⟩
    · intro b hb c hc
      simp only [InverseTransformedGamma.logLik_reciprocal, inv_inv, add_le_add_iff_right]
      exact hm b hb c⁻¹ (inv_pos.mpr hc)
    · simpa only [InverseTransformedGamma.logLik_reciprocal, inv_inv] using
        hd.add_const (-2 * Gamma.avgLog x)

/-- The complete inverse stationary list is finite on nonconstant data. -/
theorem finite_stationary (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j) :
    {p | Stationary x p}.Finite := by
  have hne' : ∃ i j, InverseTransformedGamma.reciprocal x i ≠
      InverseTransformedGamma.reciprocal x j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (inv_injective h)⟩
  exact (GG4TransformedGamma.finite_stationary hn (fun i ↦ inv_pos.mpr (hx i)) hne').subset
    fun p hp ↦ (stationary_iff_reciprocal x p).mp hp

/-- A finite fit exists exactly when an entry of the complete stationary
list reaches the better excluded face, including a tie. Constant data
give unbounded likelihood. -/
theorem all_free_criterion (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    ∃ j : Fin n, (∀ i, x j ≤ x i) ∧
      let V := Gamma.avg (fun i ↦ (log (x i) - Gamma.avgLog x)^2)
      let N := -log (2 * π) / 2 - log V / 2 - 1 / 2 - Gamma.avgLog x
      let P := log (Gamma.avgLog x - log (x j))⁻¹ - Gamma.avgLog x - 1
      ((∃ i j, x i ≠ x j) →
        ∃ S : Finset ℝ, (∀ t, t ∈ S ↔ Stationary x t) ∧
          ((∃ k > 0, ∃ t > 0, ∃ a > 0, ∀ k' > 0, ∀ t' > 0, ∀ a' > 0,
              InverseTransformedGamma.logLik x k' t' a' ≤ InverseTransformedGamma.logLik x k t a) ↔
            ∃ k > 0, ∃ t ∈ S, ∃ a > 0,
              (∀ k' > 0, ∀ a' > 0, InverseTransformedGamma.logLik x k' t a' ≤
                InverseTransformedGamma.logLik x k t a) ∧
              max N P ≤ InverseTransformedGamma.logLik x k t a)) ∧
      ((∀ i j, x i = x j) →
        ∀ C : ℝ, ∃ k > 0, ∃ t > 0, ∃ a > 0, C < InverseTransformedGamma.logLik x k t a) := by
  classical
  obtain ⟨j, _, hj'⟩ := Finset.exists_min_image Finset.univ x
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hj i := hj' i (Finset.mem_univ i)
  refine ⟨j, hj, ?_⟩
  intro V N P
  have h := GT3TransformedGamma.inverse_criterion hn hx j hj
  refine ⟨fun hne ↦ ?_, h.2⟩
  have hf := finite_stationary hn hx hne
  refine ⟨hf.toFinset, fun t ↦ hf.mem_toFinset, (h.1 hne).trans ?_⟩
  constructor
  · rintro ⟨k, hk, t, ht, a, ha, hm, hd, hv⟩
    exact ⟨k, hk, t, hf.mem_toFinset.mpr ⟨ht, k, hk, a, ha, hm, hd⟩, a, ha, hm, hv⟩
  · rintro ⟨k, hk, t, ht, a, ha, hm, hv⟩
    obtain ⟨ht', b, hb, c, hc, hfit, hd⟩ := hf.mem_toFinset.mp ht
    have he : (k, a) = (b, c) :=
      (InverseTransformedGamma.heldPower hn hx hne ht').unique
        ⟨⟨hk, ha⟩, fun q hq ↦ hm q.1 hq.1 q.2 hq.2⟩
        ⟨⟨hb, hc⟩, fun q hq ↦ hfit q.1 hq.1 q.2 hq.2⟩
    have hk' := congrArg Prod.fst he
    have ha' := congrArg Prod.snd he
    dsimp at hk' ha'
    subst b c
    exact ⟨k, hk, t, ht', a, ha, hm, hd, hv⟩

end
end UnivariateML.GG4InverseTransformedGamma
end
