module

public import Mathlib.Analysis.Convex.Basic
public import Mathlib.Basic.Real.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-! # Growing integer size is not a convex half-space fit domain

The inverse-size coordinate accumulates at zero, but contains no
interval of positive values. A convex-domain MLE theorem cannot simply
be applied to the actual integer-size fitted domain.
-/

public section

open Set

namespace Asymptotics.DiscreteGrowingSizeFace

def inverseSize : Set ℝ := {t | t = 0 ∨ ∃ n : ℕ, 0 < n ∧ t = (n:ℝ)⁻¹}

theorem gap {t : ℝ} (ht : t ∈ inverseSize) :
    t = 1 ∨ t ≤ 1/2 := by
  rcases ht with h | ⟨n,hn,h⟩
  · right
    rw [h]
    norm_num
  · by_cases he : n = 1
    · left
      simp [h,he]
    · right
      have h2 : (2:ℝ) ≤ n := by exact_mod_cast (show 2 ≤ n by omega)
      rw [h]
      simpa [one_div] using
        (one_div_le_one_div_of_le (by norm_num : (0:ℝ) < 2) h2)

theorem inverseSize_not_convex : ¬ Convex ℝ inverseSize := by
  intro h
  have h0 : (0:ℝ) ∈ inverseSize := Or.inl rfl
  have h1 : (1:ℝ) ∈ inverseSize := Or.inr ⟨1,by norm_num,by norm_num⟩
  have hm := h h0 h1 (a := (1/4:ℝ)) (b := (3/4:ℝ))
    (by norm_num) (by norm_num) (by norm_num)
  have h' : (3/4:ℝ) ∈ inverseSize := by simpa [smul_eq_mul] using hm
  rcases gap h' with he | he <;> norm_num at he

/-- The nonconvexity persists in every neighborhood of the seam. -/
theorem no_local_convex {ε : ℝ} (hε : 0 < ε) :
    ¬ Convex ℝ (inverseSize ∩ Icc 0 ε) := by
  obtain ⟨n, hn⟩ := exists_nat_gt (max 1 ε⁻¹)
  have hn1 : (1:ℝ) < n := (le_max_left _ _).trans_lt hn
  have hnε : ε⁻¹ < (n:ℝ) := (le_max_right _ _).trans_lt hn
  have hn0 : (0:ℝ) < n := by linarith
  have hN : 0 < n := by exact_mod_cast hn0
  have hnε' : (n:ℝ)⁻¹ < ε := by
    rw [inv_lt_comm₀ hn0 hε]
    exact hnε
  let a : ℝ := (n:ℝ)⁻¹
  let b : ℝ := ((n+1:ℕ):ℝ)⁻¹
  have hb0 : 0 < b := by dsimp [b]; positivity
  have ha0 : 0 < a := inv_pos.mpr hn0
  have hba : b < a := by
    dsimp [a,b]
    apply inv_strictAnti₀ hn0
    push_cast
    linarith
  have ha : a ∈ inverseSize ∩ Icc 0 ε :=
    ⟨Or.inr ⟨n,hN,rfl⟩,ha0.le,hnε'.le⟩
  have hb : b ∈ inverseSize ∩ Icc 0 ε :=
    ⟨Or.inr ⟨n+1,Nat.succ_pos _,rfl⟩,hb0.le,hba.le.trans hnε'.le⟩
  intro hc
  have hm := hc ha hb (a := (1/2:ℝ)) (b := (1/2:ℝ))
    (by norm_num) (by norm_num) (by norm_num)
  have ht : (a+b)/2 ∈ inverseSize := by
    convert hm.1 using 1 <;> simp [smul_eq_mul] <;> ring
  have hlow : b < (a+b)/2 := by linarith
  have hhigh : (a+b)/2 < a := by linarith
  rcases ht with he | ⟨k,hk,he⟩
  · linarith
  · have hk0 : (0:ℝ) < k := by exact_mod_cast hk
    rcases le_or_gt k n with hkn | hkn
    · have hcast : (k:ℝ) ≤ n := by exact_mod_cast hkn
      have h := inv_anti₀ hk0 hcast
      dsimp [a] at hhigh
      rw [he] at hhigh
      linarith
    · have hcast : ((n+1:ℕ):ℝ) ≤ k := by exact_mod_cast (show n+1 ≤ k by omega)
      have h := inv_anti₀ (show (0:ℝ) < ((n+1:ℕ):ℝ) by positivity) hcast
      dsimp [b] at hlow
      rw [he] at hlow
      linarith

end Asymptotics.DiscreteGrowingSizeFace

end
