module

public import Asymptotics.Families.EdgeOrder

set_option linter.style.header false

/-! # Confinement from an empirical lower count bound

One lower bound on counts controls every join below the cutoff and every
width, including exact support contact. The sample is in scaled depth
units. The count deficit is bounded by B.

## Deviations

This module treats the normalized linear term minus crossing penalties.
The bulk likelihood error is handled separately.
-/

@[expose] public section
open Set MeasureTheory
namespace Asymptotics.ThinEdge

variable {n : ℕ} {x : Fin n → ℝ} {L : ℝ → ℝ} {r R B b : ℝ}

def CountBound (x : Fin n → ℝ) (r R B : ℝ) : Prop :=
  ∀ z ∈ Ioo (0 : ℝ) R, z / r - B ≤
    ∑ j : Fin n, (Iic z).indicator (fun _ ↦ (1 : ℝ)) (x j)

def Admissible (x : Fin n → ℝ) (D A : ℝ) : Prop :=
  0 ≤ A ∧ (A = 0 → ∀ j, D ≤ x j)

/-- For zero width the quotient is zero by convention in Lean.
Admissibility and L 0 = 0 then give the hard value D. -/
noncomputable def empirical (L : ℝ → ℝ) (x : Fin n → ℝ) (D A : ℝ) : ℝ :=
  D - A - ∑ j : Fin n, L (max ((D - x j) / A) 0)

private theorem prefix_cost (hc : ContinuousOn L (Ici 0)) (hm : MonotoneOn L (Ici 0))
    (h0 : L 0 = 0) (hb : ∀ t : ℝ, 0 ≤ t → b * t - 1 ≤ ∫ z in (0 : ℝ)..t, L z)
    (hr : 0 < r) (hB : 0 < B) (hx : CountBound x r R B)
    {D A : ℝ} (hD : D < R) (hA : 0 < A) {k : ℕ} (hk : r * (B + 1) + r * k ≤ D) :
    b * k - A / r ≤ ∑ j : Fin n, L (max ((D - x j) / A) 0) := by
  let M := r * (B + 1)
  have hM : 0 < M := by unfold M; positivity
  have hcnt (i : ℕ) (hi : i < k) : (i : ℝ) <
      ∑ j : Fin n, (Iic (M + r * i)).indicator (fun _ ↦ (1 : ℝ)) (x j) := by
    have hle : M + r * i ≤ D := le_trans
      (add_le_add_right (mul_le_mul_of_nonneg_left (Nat.cast_le.mpr hi.le) hr.le) _) hk
    refine lt_of_lt_of_le ?_ (hx _ ⟨by positivity, hle.trans_lt hD⟩)
    rw [lt_sub_iff_add_lt, lt_div_iff₀ hr]
    unfold M
    linarith
  obtain ⟨Y,hY,hs⟩ := order_bound x (fun i ↦ M + r * i) hcnt
  refine (prefix_bound hc hm hb hr hA hY hk).trans
    (hs (fun t ↦ L (max ((D - t) / A) 0)) ?_)
  exact fun _ ↦ h0.ge.trans (hm le_rfl (le_max_right _ _) (le_max_right _ _))

theorem empirical_le (hm : MonotoneOn L (Ici 0)) (h0 : L 0 = 0) (x : Fin n → ℝ)
    (D A : ℝ) : empirical L x D A ≤ D - A := by
  exact sub_le_self _ (Finset.sum_nonneg fun _ _ ↦
    h0.ge.trans (hm le_rfl (le_max_right _ _) (le_max_right _ _)))

theorem empirical_bound (hc : ContinuousOn L (Ici 0)) (hm : MonotoneOn L (Ici 0))
    (h0 : L 0 = 0) (hb0 : 0 < b)
    (hb : ∀ t : ℝ, 0 ≤ t → b * t - 1 ≤ ∫ z in (0 : ℝ)..t, L z)
    (hr : 0 < r) (hB : 0 < B) (hx : CountBound x r R B)
    {D A : ℝ} (hD : D < R) (ha : Admissible x D A) :
    r * empirical L x D A + (b - r) * D + (r - 1) * A ≤ b * r * (B + 2) := by
  let M := r * (B + 1)
  have hM : 0 < M := by unfold M; positivity
  rcases le_or_gt D M with hd | hd
  · unfold M at hd
    linarith only [mul_le_mul_of_nonneg_left (empirical_le hm h0 x D A) hr.le,
      mul_le_mul_of_nonneg_left hd hb0.le, ha.1, mul_pos hb0 hr]
  have hA : 0 < A := by
    apply lt_of_le_of_ne ha.1
    intro h
    have hp : 0 < M / r - B := by
      unfold M
      rw [mul_div_cancel_left₀ _ hr.ne']
      linarith
    obtain ⟨j,hj⟩ := min_bound x (hp.trans_le (hx _ ⟨hM, hd.trans hD⟩))
    exact hd.not_ge ((ha.2 h.symm j).trans hj)
  let k := ⌊(D - M) / r⌋₊
  have hk : (k : ℝ) * r ≤ D - M :=
    (le_div_iff₀ hr).mp (Nat.floor_le (div_nonneg (sub_nonneg.mpr hd.le) hr.le))
  have hu : D - M < ((k : ℝ) + 1) * r :=
    (div_lt_iff₀ hr).mp (Nat.lt_floor_add_one _)
  have hg := prefix_cost hc hm h0 hb hr hB hx hD hA (k := k)
    (by change M + r * k ≤ D; linarith)
  have hg' := mul_le_mul_of_nonneg_right hg hr.le
  rw [sub_mul, div_mul_cancel₀ A hr.ne'] at hg'
  unfold M at hu
  unfold empirical
  linarith only [hg', mul_lt_mul_of_pos_left hu hb0]

end Asymptotics.ThinEdge
