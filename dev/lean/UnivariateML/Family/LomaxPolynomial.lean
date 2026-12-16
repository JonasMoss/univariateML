module

public import Mathlib.Algebra.Polynomial.BigOperators
public import Mathlib.Basic.Real.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The Lomax score derivative polynomial

For a positive sample, the pole corresponding to observation `x i` is
`a i = -(x i)⁻¹`. The denominator uses one factor per distinct pole.
The sums in the numerator retain the sample multiplicities.
-/

@[expose] public section

open Polynomial

namespace UnivariateML.LomaxPolynomial

noncomputable section

/-- The monic polynomial with simple roots at the distinct poles. -/
def denom (s : Finset ℝ) : ℝ[X] := ∏ b ∈ s, (X - C b)

/-- Numerator of the derivative of the transformed score, using sums
over observations in place of weighted sums over levels. -/
def num {n : ℕ} (s : Finset ℝ) (a : Fin n → ℝ) : ℝ[X] :=
  (∑ i, denom (s.erase (a i))) * (∑ i, C (-a i) * denom (s.erase (a i))) ^ 2 -
    C ((n : ℝ) ^ 2) * denom s * (∑ i, C (-a i) * denom (s.erase (a i)) ^ 2)

theorem eval_denom (s : Finset ℝ) (z : ℝ) : (denom s).eval z = ∏ b ∈ s, (z - b) := by
  simp [denom, eval_prod]

theorem degree_denom (s : Finset ℝ) : (denom s).natDegree = s.card := by
  unfold denom
  rw [natDegree_prod_of_monic _ _ (fun b _ ↦ monic_X_sub_C b)]
  simp

/-- On `k` distinct levels the numerator has degree at most `3k - 2`. -/
theorem degree_bound {n : ℕ} (a : Fin n → ℝ) (s : Finset ℝ)
    (hs : s = Finset.univ.image a) (hn : 0 < n) :
    (num s a).natDegree + 2 ≤ 3 * s.card := by
  have hm (i : Fin n) : a i ∈ s := hs ▸ Finset.mem_image_of_mem a (Finset.mem_univ i)
  have hpos := Finset.card_pos.mpr ⟨_, hm ⟨0, hn⟩⟩
  have hd (i : Fin n) : (denom (s.erase (a i))).natDegree ≤ s.card - 1 := by
    rw [degree_denom, Finset.card_erase_of_mem (hm i)]
  have h₁ : (∑ i, denom (s.erase (a i))).natDegree ≤ s.card - 1 :=
    natDegree_sum_le_of_forall_le _ _ fun i _ ↦ hd i
  have h₂ : (∑ i, C (-a i) * denom (s.erase (a i))).natDegree ≤ s.card - 1 :=
    natDegree_sum_le_of_forall_le _ _ fun i _ ↦ (natDegree_C_mul_le _ _).trans (hd i)
  have h₃ : (∑ i, C (-a i) * denom (s.erase (a i)) ^ 2).natDegree ≤ 2 * (s.card - 1) :=
    natDegree_sum_le_of_forall_le _ _ fun i _ ↦ (natDegree_C_mul_le _ _).trans
      (natDegree_pow_le.trans (Nat.mul_le_mul_left 2 (hd i)))
  have h₄ : (C ((n : ℝ) ^ 2) * denom s).natDegree ≤ s.card :=
    (natDegree_C_mul_le _ _).trans (degree_denom s).le
  unfold num
  refine Nat.add_le_of_le_sub ?_ ((natDegree_sub_le _ _).trans (max_le ?_ ?_))
  · omega
  · exact (natDegree_mul_le_of_le h₁ (natDegree_pow_le.trans (Nat.mul_le_mul_left 2 h₂))).trans
      (by omega)
  · exact (natDegree_mul_le_of_le h₄ h₃).trans (by omega)

private theorem eval_denom_zero {s : Finset ℝ} {z : ℝ} (hz : z ∈ s) :
    (denom s).eval z = 0 := by
  rw [eval_denom]
  exact Finset.prod_eq_zero hz (sub_self z)

/-- At each pole the sign of the numerator agrees with that of the product
of the remaining linear factors, including when an observation repeats. -/
theorem pole_sign {n : ℕ} (a : Fin n → ℝ) (s : Finset ℝ)
    (hs : s = Finset.univ.image a) (ha : ∀ i, a i < 0) :
    ∀ z ∈ s, 0 < (num s a).eval z * ∏ b ∈ s.erase z, (z - b) := by
  intro z hz
  obtain ⟨j, _, hj⟩ := Finset.mem_image.mp (hs ▸ hz : z ∈ Finset.univ.image a)
  have hzneg : z < 0 := hj ▸ ha j
  let m := (Finset.univ.filter (fun i ↦ a i = z)).card
  have hm : 0 < m := Finset.card_pos.mpr ⟨j, Finset.mem_filter.mpr ⟨Finset.mem_univ _, hj⟩⟩
  let d := (denom (s.erase z)).eval z
  have hd : d ≠ 0 := by
    unfold d
    rw [eval_denom]
    exact Finset.prod_ne_zero_iff.mpr fun b hb ↦ sub_ne_zero.mpr (Finset.mem_erase.mp hb).1.symm
  have hsum (c : ℝ → ℝ) :
      ∑ i, c (a i) * (denom (s.erase (a i))).eval z = (m : ℝ) * (c z * d) := by
    calc
      _ = ∑ i, if a i = z then c z * d else 0 := by
        apply Finset.sum_congr rfl
        intro i _
        split
        · next h => rw [h]
        · next h => rw [eval_denom_zero (Finset.mem_erase.mpr ⟨Ne.symm h, hz⟩), mul_zero]
      _ = _ := by rw [← Finset.sum_filter, Finset.sum_const, nsmul_eq_mul]
  have h₁ := hsum (fun _ ↦ 1)
  simp only [one_mul] at h₁
  rw [← eval_denom, num, eval_sub, eval_mul, eval_pow, eval_mul, eval_mul,
    eval_denom_zero hz, mul_zero, zero_mul, sub_zero]
  simp only [eval_finsetSum, eval_mul, eval_C, h₁, hsum (fun t ↦ -t)]
  change 0 < (m : ℝ) * d * ((m : ℝ) * (-z * d)) ^ 2 * d
  rw [show (m : ℝ) * d * ((m : ℝ) * (-z * d)) ^ 2 * d =
    (m : ℝ) ^ 3 * z ^ 2 * d ^ 4 by ring]
  have hzne := hzneg.ne
  positivity

end

end UnivariateML.LomaxPolynomial
