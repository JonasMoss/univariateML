module

public import Asymptotics.Families.FKMLContactProfilePath
import Mathlib.Tactic

set_option linter.style.header false

/-! # Projecting the FKML profile root to the feasible half-line, issue #142

The path from a feasible point to the projected root stays in the
support and preserves any directional derivative bound toward the root.
-/

@[expose] public section
noncomputable section
open Set
namespace Asymptotics.FKMLContact

def projectShift (L : Bool) (t e r Z : ℝ) :=
  if L then max (r*(t*e)) Z else min (r*(-e)) Z

variable {L : Bool} {t e r Y Z : ℝ} {n : ℕ} {g : ℕ → ℝ}

theorem projectShift_mem (hr : 0 < r) (hY : allowed L t e Y) :
    allowed L t e (projectShift L t e r Z/r) ∧ projectShift L t e r Z/r ∈ uIcc Y (Z/r) := by
  cases L <;> simp only [allowed,projectShift,Bool.false_eq_true,↓reduceIte] at hY ⊢
  · rcases le_total (r*(-e)) Z with h|h
    · rw [min_eq_left h,mul_div_cancel_left₀ _ hr.ne']
      exact ⟨le_rfl,le_trans (min_le_left _ _) hY,
        le_trans ((le_div_iff₀ hr).mpr (by rwa [mul_comm])) (le_max_right _ _)⟩
    rw [min_eq_right h]
    exact ⟨(div_le_iff₀ hr).mpr (by rwa [mul_comm]),right_mem_uIcc⟩
  rcases le_total (r*(t*e)) Z with h|h
  · rw [max_eq_right h]
    exact ⟨(le_div_iff₀ hr).mpr (by rwa [mul_comm]),right_mem_uIcc⟩
  rw [max_eq_left h,mul_div_cancel_left₀ _ hr.ne']
  exact ⟨le_rfl,le_trans (min_le_right _ _) ((div_le_iff₀ hr).mpr (by rwa [mul_comm])),
    le_trans hY (le_max_left _ _)⟩

private theorem toward {u z : ℝ} (h : u ≤ z ∧ z ≤ Z ∨ Z ≤ z ∧ z ≤ u) :
    |u-z| ≤ |u-Z| ∧
    ∀ U c : ℝ, c*|u-Z| ≤ (Z-u)*U → c*|u-z| ≤ (z-u)*U := by
  rcases h with ⟨hz,hZ⟩|⟨hZ,hz⟩
  · rw [abs_of_nonpos (sub_nonpos.mpr hz),abs_of_nonpos (sub_nonpos.mpr (hz.trans hZ)),
      neg_sub,neg_sub]
    refine ⟨by linarith,?_⟩
    intro U c hc
    rcases hz.eq_or_lt with he|he
    · simp [he]
    rw [mul_comm (Z-u)] at hc
    rw [mul_comm (z-u)]
    exact mul_le_mul_of_nonneg_right (le_of_mul_le_mul_right hc (sub_pos.mpr (he.trans_le hZ)))
      (sub_nonneg.mpr hz)
  rw [abs_of_nonneg (sub_nonneg.mpr hz),abs_of_nonneg (sub_nonneg.mpr (hZ.trans hz))]
  refine ⟨by linarith,?_⟩
  intro U c hc
  rcases hz.eq_or_lt with he|he
  · simp [he]
  rw [show (Z-u)*U = -U*(u-Z) by ring] at hc
  rw [show (z-u)*U = -U*(u-z) by ring]
  exact mul_le_mul_of_nonneg_right (le_of_mul_le_mul_right hc (sub_pos.mpr (hZ.trans_lt he)))
    (sub_nonneg.mpr hz)

theorem projectShift_path (hr : 0 < r) (hY : allowed L t e Y) (hY' : -1 < Y)
    (hZ : -1 < Z/r) (hg : ∀ j < n, 0 < g j + Z/r) (hy : ∀ j < n, 0 < g j + Y) :
    let z := projectShift L t e r Z
    ∀ x ∈ uIcc Y (z/r), allowed L t e x ∧ -1 < x ∧ (∀ j < n, 0 < g j+x) ∧
      |x| ≤ max |Y| |Z/r| ∧ |r*x-z| ≤ |r*x-Z| ∧
      ∀ U c : ℝ, c*|r*x-Z| ≤ (Z-r*x)*U → c*|r*x-z| ≤ (z-r*x)*U := by
  intro z x hx
  obtain ⟨ha,hz⟩ := projectShift_mem (Z:=Z) hr hY
  have hu : x ∈ uIcc Y (Z/r) := uIcc_subset_uIcc left_mem_uIcc hz hx
  refine ⟨?_,(lt_min hY' hZ).trans_le hu.1,?_,?_,toward ?_⟩
  · cases L <;> simp only [allowed,Bool.false_eq_true,↓reduceIte] at hY ha ⊢
    · exact hx.2.trans (max_le hY ha)
    exact (le_min hY ha).trans hx.1
  · intro j hj
    have hl : -g j < min Y (Z/r) :=
      lt_min (by linarith [hy j hj]) (by linarith [hg j hj])
    linarith [hl.trans_le hu.1]
  · apply abs_le.mpr
    constructor
    · apply le_trans _ hu.1
      exact le_min ((neg_le_neg (le_max_left _ _)).trans (neg_abs_le _))
        ((neg_le_neg (le_max_right _ _)).trans (neg_abs_le _))
    exact hu.2.trans (max_le_max (le_abs_self _) (le_abs_self _))
  · change z/r ∈ uIcc Y (Z/r) at hz
    rcases le_total Y (Z/r) with h|h
    · rw [uIcc_of_le h] at hz
      rw [uIcc_of_le hz.1] at hx
      exact Or.inl ⟨by rw [mul_comm]; exact (le_div_iff₀ hr).mp hx.2,
        (div_le_div_iff_of_pos_right hr).mp hz.2⟩
    rw [uIcc_comm,uIcc_of_le h] at hz
    rw [uIcc_comm,uIcc_of_le hz.2] at hx
    exact Or.inr ⟨(div_le_div_iff_of_pos_right hr).mp hz.1,
      by rw [mul_comm r]; exact (div_le_iff₀ hr).mp hx.1⟩

end Asymptotics.FKMLContact
