module

public import UnivariateML.Family.AE5Lomax

set_option linter.style.header false

/-! Identities for transferring fixed-count likelihoods to expanded samples. -/

@[expose] public section

namespace UnivariateML.AE6Counts

open Set

noncomputable section

variable {n : ℕ}

theorem sum_expanded (w : Fin n → ℕ) (x : Fin n → ℝ) (f : ℝ → ℝ) :
    ∑ j, f (AE5Lomax.expanded w x j) = ∑ i, (w i : ℝ) * f (x i) := by
  classical
  calc
    _ = ∑ j : Σ i, Fin (w i), f (x j.1) :=
      (Fintype.sum_equiv (Fintype.equivFin _) _ _
        (fun j ↦ by simp [AE5Lomax.expanded])).symm
    _ = _ := by rw [Fintype.sum_sigma]; simp

theorem exists_expanded_iff {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (x : Fin n → ℝ)
    (P : ℝ → Prop) : (∃ j, P (AE5Lomax.expanded w x j)) ↔ ∃ i, P (x i) := by
  constructor
  · rintro ⟨j, hj⟩
    exact ⟨_, hj⟩
  · rintro ⟨i, hi⟩
    let j : Σ i, Fin (w i) := ⟨i, ⟨0, hw i⟩⟩
    exact ⟨Fintype.equivFin _ j, by simpa [AE5Lomax.expanded, j] using hi⟩

theorem expanded_card_pos {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    0 < Fintype.card (Σ i, Fin (w i)) :=
  Fintype.card_pos_iff.mpr ⟨⟨⟨0, hn⟩, ⟨0, hw ⟨0, hn⟩⟩⟩⟩

/-- Positive multiplicities preserve the set of observed levels. -/
theorem nonconstant_expanded_iff {w : Fin n → ℕ} (hw : ∀ i, 0 < w i) (x : Fin n → ℝ) :
    (∃ i j, AE5Lomax.expanded w x i ≠ AE5Lomax.expanded w x j) ↔ ∃ i j, x i ≠ x j := by
  constructor
  · rintro ⟨i, j, hij⟩
    exact ⟨_, _, hij⟩
  · rintro ⟨i, j, hij⟩
    obtain ⟨i', hi'⟩ := (exists_expanded_iff hw x (· = x i)).mpr ⟨i, rfl⟩
    obtain ⟨j', hj'⟩ := (exists_expanded_iff hw x (· = x j)).mpr ⟨j, rfl⟩
    exact ⟨i', j', by simpa only [hi', hj'] using hij⟩

/-- A change of parameter coordinates and a strictly monotone change of
objective values preserve the whole maximizing set. -/
theorem winner_equiv {P Q X : Type*} {S : Set (P × X)} {L : P → X → ℝ}
    {D : Set Q} {K : Q → ℝ} {x : X} (e : P ≃ Q) (f : ℝ → ℝ)
    (hf : StrictMono f) (hs : ∀ q, (e.symm q, x) ∈ S ↔ q ∈ D)
    (hL : ∀ q ∈ D, L (e.symm q) x = f (K q)) (q : Q) :
    UniqueAE.Winner S L x (e.symm q) ↔ q ∈ D ∧ IsMaxOn K D q := by
  constructor
  · rintro ⟨hq, hm⟩
    have hq' := (hs q).mp hq
    refine ⟨hq', fun r hr ↦ hf.le_iff_le.mp ?_⟩
    rw [← hL r hr, ← hL q hq']
    exact hm (e.symm r) ((hs r).mpr hr)
  · rintro ⟨hq, hm⟩
    refine ⟨(hs q).mpr hq, fun p hp ↦ ?_⟩
    have hq' : e p ∈ D := (hs (e p)).mp (by simpa only [Equiv.symm_apply_apply] using hp)
    simpa only [← hL (e p) hq', ← hL q hq, Equiv.symm_apply_apply] using hf.monotone (hm hq')

theorem existsUnique_iff_exists {P : Type*} {R : P → Prop}
    (h : ∀ p q, R p → R q → p = q) : (∃! p, R p) ↔ ∃ p, R p :=
  ⟨ExistsUnique.exists, fun ⟨p, hp⟩ ↦ ⟨p, hp, fun q hq ↦ h q p hq hp⟩⟩

end

end UnivariateML.AE6Counts

end
