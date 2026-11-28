module

public import UnivariateML.Family.Base7bHyperResidue

import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp

@[expose] public section

open Set Polynomial UnivariateML.Hypergeometric

namespace UnivariateML.MC2HyperHeld

private theorem eligible_ray_has_tail {h a d k : ℕ} (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) (ha : 0 < a) (had : a < d)
    (e : ℤ) (r : ℕ) (hr : (d : ℤ) ∣ (a : ℤ) * r + e) (B : ℕ) :
    ∃ N ≥ B, ∃ m : ℕ, k ≤ N ∧ (∀ i, Compatible m N k (x i)) ∧
      (d : ℤ) * m = (a : ℤ) * N + e := by
  obtain ⟨q, hq⟩ := hr
  let c : ℕ := B + e.natAbs + d * k + 1
  let N := r + d * c
  let M : ℤ := q + (a : ℤ) * c
  have hd : 0 < d := ha.trans had
  have hcN : c ≤ N := by
    calc
      c = 1 * c := (one_mul c).symm
      _ ≤ d * c := Nat.mul_le_mul_right c hd
      _ ≤ N := Nat.le_add_left _ _
  have hN : B ≤ N := (by dsimp [c]; omega : B ≤ c).trans hcN
  have H₁ : e.natAbs + d * k ≤ N := (by dsimp [c]; omega : e.natAbs + d * k ≤ c).trans hcN
  have hN' : (e.natAbs : ℤ) + d * k ≤ (N : ℤ) := by exact_mod_cast H₁
  have hM : (d : ℤ) * M = (a : ℤ) * N + e := by
    dsimp [M, N]
    linear_combination -hq
  have hE₁ : -(e.natAbs : ℤ) ≤ e := by omega
  have hE₂ : e ≤ (e.natAbs : ℤ) := by omega
  have ha' : (1 : ℤ) ≤ a := by exact_mod_cast ha
  have hda : (a : ℤ) + 1 ≤ d := by exact_mod_cast (Nat.succ_le_of_lt had)
  have hd' : (0 : ℤ) < d := by exact_mod_cast hd
  have hMlo : (k : ℤ) ≤ M := by
    by_contra! H
    have h₁ := mul_lt_mul_of_pos_left H hd'
    have h₂ := mul_le_mul_of_nonneg_right ha' (Int.natCast_nonneg N)
    nlinarith only [h₁, h₂, hM, hN', hE₁]
  have hMhi : M + k ≤ (N : ℤ) := by
    by_contra! H
    have h₁ := mul_lt_mul_of_pos_left H hd'
    have h₂ := mul_le_mul_of_nonneg_right hda (Int.natCast_nonneg N)
    nlinarith only [h₁, h₂, hM, hN', hE₂]
  let m := M.toNat
  have hm : (m : ℤ) = M := Int.toNat_of_nonneg ((Int.natCast_nonneg k).trans hMlo)
  have hmk : k ≤ m := by exact_mod_cast (show (k : ℤ) ≤ m by rw [hm]; exact hMlo)
  have hmN : m + k ≤ N := by exact_mod_cast (show (m : ℤ) + k ≤ N by rw [hm]; exact hMhi)
  exact ⟨N, hN, m, by omega, fun i ↦
    ⟨by omega, by omega, (hx i).trans hmk, hx i, by omega⟩, by rw [hm, hM]⟩

private theorem residue_eligible {a d N : ℕ} (e : ℤ) (hd : 0 < d) (h : (d : ℤ) ∣ a * (N : ℤ) + e) :
    ∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e := by
  refine ⟨N % d, Nat.mod_lt _ hd, ?_⟩
  have H : (N % d : ℕ) + d * (N / d) = N := Nat.mod_add_div _ _
  have H' : ((N % d : ℕ) : ℤ) + (d : ℤ) * ((N / d : ℕ) : ℤ) = N := by exact_mod_cast H
  have hsub : (d : ℤ) ∣ a * (d : ℤ) * ((N / d : ℕ) : ℤ) := by
    exact ⟨(a : ℤ) * ((N / d : ℕ) : ℤ), by ring⟩
  have E := dvd_sub h hsub
  convert E using 1
  linear_combination (a : ℤ) * H'

private theorem strict_draw_test {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) (hS : 0 < ∑ i, (x i : ℝ)) (hT : 0 < ∑ i, ((k : ℝ)-x i)) :
    let a : ℕ := ∑ i, x i
    let d := h*k
    let E := Finset.Icc (-((d*(k+3) : ℕ) : ℤ)) ((d*(k+3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    ∃ (B : ℕ) (P : ℤ → ℚ[X]),
      ((∃ v ∈ D, (F : ℝ) < L v) ↔
        (∃ N < B, ∃ m, (m,N) ∈ D ∧ (F : ℝ) < L (m,N)) ∨
        (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ)*j+e) ∧ 0 < (P e).leadingCoeff)) := by
  intro a d E D L F
  have hSr : (a : ℝ) = ∑ i, (x i : ℝ) := by simp [a]
  have htotal : (d : ℝ) = (∑ i, (x i : ℝ)) + ∑ i, ((k : ℝ) - x i) := by
    simp [d, Finset.sum_sub_distrib, nsmul_eq_mul]
  have ha : 0 < a := by
    have H : 0 < (a : ℝ) := hSr ▸ hS
    exact_mod_cast H
  have had : a < d := by
    have H : (a : ℝ) < (d : ℝ) := by rw [hSr,htotal]; linarith
    exact_mod_cast H
  have hd : 0 < d := ha.trans had
  have hk : 0 < k := by
    by_contra! hk
    have h0 : k = 0 := by omega
    simp [d,h0] at hd
  obtain ⟨B,P,hB,hP⟩ := Base7bHyperResidue.held_draw_affine_tail_table hh k x hx hS hT F
  refine ⟨B,P,⟨?_,?_⟩⟩
  · rintro ⟨⟨m,N⟩,hv,hvF⟩
    by_cases hN : N < B
    · exact .inl ⟨N,hN,m,hv,hvF⟩
    have hN' : B ≤ N := le_of_not_gt hN
    have hm : m ∈ compositionDomain N k x := ⟨hv.1, fun i ↦ (hv.2.2 i).2.2⟩
    obtain ⟨u,hu,hslice⟩ := composition_maximizers x hh hk hv.2.1 ⟨m,hm⟩
    have hw := (hslice u).mpr (Or.inl rfl)
    obtain ⟨e,he,hrel⟩ := hB N hN' u hw.1 hw.2
    have hc (i : Fin h) : Compatible u N k (x i) :=
      ⟨hu.1,hv.2.1,(hu.2 i).1,(hu.2 i).2⟩
    exact .inr ⟨e,he,residue_eligible e hd ⟨u,hrel.symm⟩,
      (hP N hN' u e he hrel hc).1.mp (hvF.trans_le (hw.2 hm))⟩
  · rintro (⟨N,_,m,hv,hval⟩ | ⟨e,he,⟨j,_,hj⟩,hsign⟩)
    · exact ⟨(m,N),hv,hval⟩
    · obtain ⟨N,hN,m,hkn,hcomp,hrel⟩ := eligible_ray_has_tail x hx ha had e j hj B
      exact ⟨(m,N),⟨(hcomp ⟨0,hh⟩).1,hkn,hcomp⟩,(hP N hN m e he hrel hcomp).1.mpr hsign⟩

/-- At fixed k, the complete winner set and the finite test for strict improvement. -/
theorem held_draw_comparison {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    (∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
        let box := {v ∈ D | v.2 < C}
        ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ∀ v ∈ D, IsMaxOn L D v ↔
          (v.2 < B ∧ L v = (F : ℝ)) ∨
          (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible v.1 v.2 1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d)) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, (F : ℝ) < L v) ↔
          (∃ N < B, ∃ u, (u, N) ∈ D ∧ (F : ℝ) < L (u, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            0 < (P e).leadingCoeff))) := by
  intro a d E D L F
  obtain ⟨hconst, hnconst, hbinary⟩ := Base7bHyperResidue.held_draw_winners hh k x hx
  refine ⟨hconst, hnconst, hbinary, ?_⟩
  rintro ⟨i, j, hij⟩
  have hpos : ∃ i, 0 < x i := by
    by_contra! H
    exact hij (by have := H i; have := H j; omega)
  have hlt : ∃ i, x i < k := by
    by_contra! H
    exact hij ((le_antisymm (hx i) (H i)).trans (le_antisymm (hx j) (H j)).symm)
  obtain ⟨u,hu⟩ := hpos
  obtain ⟨v,hv⟩ := hlt
  have hS : 0 < ∑ i, (x i : ℝ) :=
    (Nat.cast_pos.mpr hu).trans_le (Finset.single_le_sum (fun i _ ↦ Nat.cast_nonneg (x i))
      (Finset.mem_univ u))
  have hT : 0 < ∑ i, ((k : ℝ)-x i) :=
    (sub_pos.mpr (by exact_mod_cast hv : (x v : ℝ) < k)).trans_le
      (Finset.single_le_sum (f := fun i ↦ (k : ℝ)-x i)
        (fun i _ ↦ sub_nonneg.mpr (by exact_mod_cast hx i)) (Finset.mem_univ v))
  exact strict_draw_test hh k x hx hS hT

/-- At fixed m, the complete winner set and the finite test for strict improvement. -/
theorem held_mark_comparison {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible k v.2 v.1 (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood k v.2 v.1 x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    (∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i j, x i ≠ x j) →
      ((∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
        let box := {v ∈ D | v.2 < C}
        ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ∀ v ∈ D, IsMaxOn L D v ↔
          (v.2 < B ∧ L v = (F : ℝ)) ∨
          (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible 1 v.2 v.1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood 1 v.2 v.1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d)) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, (F : ℝ) < L v) ↔
          (∃ N < B, ∃ u, (u, N) ∈ D ∧ (F : ℝ) < L (u, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            0 < (P e).leadingCoeff))) := by
  intro a d E D L F
  obtain ⟨hconst, hnconst, hbinary⟩ := Base7bHyperResidue.held_mark_winners hh k x hx
  refine ⟨hconst, hnconst, hbinary, ?_⟩
  let D' := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
  let L' := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
  have hD : D = D' := by
    ext v
    change (_ ∧ _ ∧ ∀ i, Compatible k v.2 v.1 (x i)) ↔
      (_ ∧ _ ∧ ∀ i, Compatible v.1 v.2 k (x i))
    constructor <;> rintro ⟨ha,hb,hc⟩ <;> refine ⟨ha,hb,fun i ↦ ?_⟩
    all_goals
      have H := hc i
      unfold Compatible at H ⊢
      omega
  have hL : L = L' := funext fun v ↦ likelihood_swap _ _ _ _
  rw [hD,hL]
  exact (held_draw_comparison hh k x hx).2.2.2

end UnivariateML.MC2HyperHeld
end
