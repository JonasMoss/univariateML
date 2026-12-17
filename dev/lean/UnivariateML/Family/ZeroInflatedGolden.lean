module

public import UnivariateML.Family.TruncZero
public import Mathlib.Tactic.LinearCombination

/-! Two global probability fits at one held inflation.
Deviations: a single sample (0,2) at size two. -/

@[expose] public section

open Set Real
namespace UnivariateML.TruncZero

/-- Exactly two global fits with size two, one zero and one count of two. -/
theorem golden_binom :
    let g := (Real.sqrt 5 - 1) / 2
    let ρ := (13 - 5 * Real.sqrt 5) / 22
    let F := fun p : ℝ => inflatedBinom 2 1 (fun _ : Fin 1 => 2) (p, ρ)
    ρ ∈ Ioo (0 : ℝ) 1 ∧ g ∈ Ioo (0 : ℝ) 1 ∧
    ∀ p ∈ Icc (0 : ℝ) 1, IsMaxOn F (Icc 0 1) p ↔ p = g ∨ p = 1 := by
  intro g ρ F
  have hs := Real.sq_sqrt (show (0 : ℝ) ≤ 5 by norm_num)
  have hg : g ^ 2 + g - 1 = 0 := by
    unfold g
    linear_combination hs / 4
  have hl : 2 < Real.sqrt 5 := by nlinarith [Real.sqrt_nonneg 5]
  have hu : Real.sqrt 5 < 5 / 2 := by nlinarith
  have hr : ρ ∈ Ioo (0 : ℝ) 1 := by
    unfold ρ
    constructor <;> linarith
  refine ⟨hr, by unfold g; constructor <;> linarith, ?_⟩
  have hρ : ρ = (4 - 5*g) / 11 := by unfold ρ g; ring
  have gap (x : ℝ) : F 1 - F x =
      (1-ρ)^2 * (1-x) * (x+2*g-1) * (x-g)^2 := by
    simp [F, inflatedBinom, hρ]
    -- The factorization holds modulo the quadratic equation for g.
    linear_combination
      (1 - ρ) * (1 - x) * ((1 - (4 - 5*g)/11) * (3*x - 2*g + 3) - (25 : ℝ)/11 * (1 + x)) * hg
  have mid (x : ℝ) (hx : x ∈ Icc (0 : ℝ) 1) : 0 < x+2*g-1 := by
    unfold g
    linarith [hx.1]
  have top : IsMaxOn F (Icc (0 : ℝ) 1) 1 := by
    intro x hx
    change F x ≤ F 1
    rw [← sub_nonneg, gap]
    exact mul_nonneg (mul_nonneg (mul_nonneg (sq_nonneg _)
      (sub_nonneg.mpr hx.2)) (mid x hx).le) (sq_nonneg _)
  intro p hp
  constructor
  · intro hm
    have h : F 1 - F p = 0 := sub_eq_zero.mpr
      (le_antisymm (hm (a := 1) (by simp)) (top hp))
    rw [gap] at h
    by_cases h1 : p = 1
    · exact Or.inr h1
    have hpos : 0 < (1-ρ)^2 * (1-p) * (p+2*g-1) :=
      mul_pos (mul_pos (pow_pos (sub_pos.mpr hr.2) 2)
        (sub_pos.mpr (lt_of_le_of_ne hp.2 h1))) (mid p hp)
    have he := (mul_eq_zero.mp h).resolve_left hpos.ne'
    exact Or.inl (sub_eq_zero.mp (sq_eq_zero_iff.mp he))
  · rintro (rfl | rfl)
    · have he : F 1 = F g := sub_eq_zero.mp (by rw [gap]; ring)
      intro x hx
      exact (top hx).trans he.le
    · exact top

end UnivariateML.TruncZero
