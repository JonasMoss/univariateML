module

public import UnivariateML.Generic.AE6Counts

set_option linter.style.header false

/-! Zero-count coordinates contribute no observations. The equivalence
below transports the physical sample to the occupied-level chart. -/

@[expose] public section

namespace UnivariateML.AE11Occupied

noncomputable section

/-- The occupied coordinates of a count vector. -/
abbrev Occupied {n : ℕ} (w : Fin n → ℕ) := {i : Fin n // 0 < w i}

/-- The positive counts in the occupied-level coordinates. -/
def counts {n : ℕ} (w : Fin n → ℕ) (i : Fin (Fintype.card (Occupied w))) : ℕ :=
  w ((Fintype.equivFin (Occupied w)).symm i).1

/-- The occupied levels of an observation vector. -/
def levels {n : ℕ} (w : Fin n → ℕ) (x : Fin n → ℝ)
    (i : Fin (Fintype.card (Occupied w))) : ℝ :=
  x ((Fintype.equivFin (Occupied w)).symm i).1

/-- Every count in the occupied-level chart is positive. -/
theorem counts_pos {n : ℕ} (w : Fin n → ℕ) (i : Fin (Fintype.card (Occupied w))) :
    0 < counts w i :=
  ((Fintype.equivFin (Occupied w)).symm i).2

private def dropEmpty {n : ℕ} (w : Fin n → ℕ) :
    (Σ i : Occupied w, Fin (w i.1)) ≃ (Σ i : Fin n, Fin (w i)) where
  toFun z := ⟨z.1.1,z.2⟩
  invFun z := ⟨⟨z.1,Nat.zero_lt_of_lt z.2.isLt⟩,z.2⟩
  left_inv := fun ⟨⟨_,_⟩,_⟩ ↦ rfl
  right_inv := fun ⟨_,_⟩ ↦ rfl

private def sampleEquiv {n : ℕ} (w : Fin n → ℕ) :
    (Σ i, Fin (counts w i)) ≃ (Σ i, Fin (w i)) :=
  (Equiv.sigmaCongrLeft (β := fun i : Occupied w ↦ Fin (w i.1))
    (Fintype.equivFin (Occupied w)).symm).trans (dropEmpty w)

/-- The expanded samples before and after deleting zero-count
coordinates coincide up to an equivalence of observation indices. -/
theorem expanded_compression {n : ℕ} (w : Fin n → ℕ) :
    ∃ e : Fin (Fintype.card (Σ i, Fin (counts w i))) ≃ Fin (Fintype.card (Σ i, Fin (w i))),
      ∀ (x : Fin n → ℝ) i,
        AE5Lomax.expanded (counts w) (levels w x) i = AE5Lomax.expanded w x (e i) := by
  refine ⟨(Fintype.equivFin _).symm.trans ((sampleEquiv w).trans (Fintype.equivFin _)),?_⟩
  intro x i
  simp only [AE5Lomax.expanded, Equiv.trans_apply, Equiv.symm_apply_apply]
  rfl

end

end UnivariateML.AE11Occupied

end
