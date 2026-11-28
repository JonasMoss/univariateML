module

public import UnivariateML.Family.Base7bHyperResidue
public import UnivariateML.Family.Discrete

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Held-design hypergeometric prefix and residue comparisons. -/

@[expose] public section

namespace UnivariateML.J4Hyper

open Set Filter Real
open scoped Topology

open Hypergeometric Polynomial Base7bHyperResidue

private theorem binomial_face_max {h k : ℕ} (x : Fin h → ℕ) (hx : ∀ i, x i ≤ k)
    (hS : 0 < ∑ i, (x i : ℝ)) (hT : 0 < ∑ i, ((k : ℝ) - x i)) :
    let p : ℝ := (∑ i, (x i : ℝ)) / ((∑ i, (x i : ℝ)) + ∑ i, ((k : ℝ) - x i))
    p ∈ Icc 0 1 ∧
      IsMaxOn (fun t ↦ ∏ i, Discrete4Hyper.binomialFace k (x i) t) (Icc 0 1) p := by
  intro p
  let S := ∑ i, x i
  let T := ∑ i, (k - x i)
  have hSr : (S : ℝ) = ∑ i, (x i : ℝ) := by simp [S]
  have hTr : (T : ℝ) = ∑ i, ((k : ℝ) - x i) := by
    simp only [T, Nat.cast_sum]
    exact Finset.sum_congr rfl fun i _ ↦ Nat.cast_sub (hx i)
  have hSp : 0 < (S : ℝ) := hSr ▸ hS
  have hTp : 0 < (T : ℝ) := hTr ▸ hT
  have hp : p = (S : ℝ) / (S + T) := by simp [p, hSr, hTr]
  have hpos : 0 < (S : ℝ) + T := add_pos hSp hTp
  have hpI : p ∈ Icc 0 1 := by
    rw [hp]
    exact ⟨div_nonneg hSp.le hpos.le, (div_le_one hpos).mpr (by linarith)⟩
  let C := ∏ i, (k.choose (x i) : ℝ)
  have hEq (t : ℝ) (ht : t ∈ Icc 0 1) :
      (∏ i, Discrete4Hyper.binomialFace k (x i) t) =
        C * Discrete.Binomial.likelihood (S : ℝ) (T : ℝ) t := by
    simp only [Discrete4Hyper.binomialFace, Finset.prod_mul_distrib, Finset.prod_pow_eq_pow_sum]
    have H : t ^ S * (1 - t) ^ T = Discrete.Binomial.likelihood (S : ℝ) (T : ℝ) t := by
      have hsn : S ≠ 0 := by exact_mod_cast hSp.ne'
      have htn : T ≠ 0 := by exact_mod_cast hTp.ne'
      by_cases he : t = 0
      · simp [he, hsn, Discrete.Binomial.likelihood, hSp.ne']
      by_cases he' : t = 1
      · simp [he', htn, Discrete.Binomial.likelihood, hTp.ne']
      have ha : 0 < t := ht.1.lt_of_ne (Ne.symm he)
      have hb : 0 < 1 - t := sub_pos.mpr (ht.2.lt_of_ne he')
      rw [Discrete.Binomial.likelihood, ite_eq_right (by simp [he, he']), exp_add,
        ← log_pow, ← log_pow, exp_log (pow_pos ha _), exp_log (pow_pos hb _)]
    rw [← H]
    dsimp [C, S, T]
    ring
  refine ⟨hpI, fun t ht ↦ ?_⟩
  change (∏ i, Discrete4Hyper.binomialFace k (x i) t) ≤ ∏ i, Discrete4Hyper.binomialFace k (x i) p
  rw [hEq t ht, hEq p hpI]
  have hm := ((Discrete.Binomial.fixed_size_mle hSp.le hTp.le hpos p hpI).mpr hp) ht
  exact mul_le_mul_of_nonneg_left hm (by dsimp [C]; positivity)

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

/-- A single cutoff and polynomial table decide both comparisons. -/
private theorem draw_interior {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) (hS : 0 < ∑ i, (x i : ℝ)) (hT : 0 < ∑ i, ((k : ℝ) - x i)) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    ∃ (B : ℕ) (P : ℤ → ℚ[X]),
      ((∀ N ≥ B, ∀ m ∈ compositionDomain N k x,
        IsMaxOn (fun v ↦ likelihood v N k x) (compositionDomain N k x) m →
        ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
      ∀ N ≥ B, ∀ (m : ℕ) (e : ℤ), e ∈ E → (d : ℤ) * m = (a : ℤ) * N + e →
        (∀ i, Compatible m N k (x i)) →
        (((F : ℝ) < likelihood m N k x ↔ 0 < (P e).leadingCoeff) ∧
         (likelihood m N k x = (F : ℝ) ↔ P e = 0) ∧
         (likelihood m N k x < (F : ℝ) ↔ (P e).leadingCoeff < 0))) ∧
      ((∃ v ∈ D, IsMaxOn L D v) ↔
        (∃ N < B, ∃ m, (m, N) ∈ D ∧ (F : ℝ) ≤ L (m, N)) ∨
        (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
          (0 < (P e).leadingCoeff ∨ P e = 0))) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∀ v ∈ D, IsMaxOn L D v ↔
        (v.2 < B ∧ L v = (F : ℝ)) ∨
        (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0)) := by
  intro a d E D L F
  have hSr : (a : ℝ) = ∑ i, (x i : ℝ) := by simp [a]
  have htotal : (d : ℝ) = (∑ i, (x i : ℝ)) + ∑ i, ((k : ℝ) - x i) := by
    simp [d, Finset.sum_sub_distrib, nsmul_eq_mul]
  have ha : 0 < a := by
    have : 0 < (a : ℝ) := hSr ▸ hS
    exact_mod_cast this
  have had : a < d := by
    have : (a : ℝ) < (d : ℝ) := by rw [hSr, htotal]; linarith
    exact_mod_cast this
  have hdr : (d : ℝ) ≠ 0 := by exact_mod_cast (ha.trans had).ne'
  have hd : 0 < d := ha.trans had
  let p : ℝ := (a : ℝ) / d
  have H := binomial_face_max x hx hS hT
  change (∑ i, (x i : ℝ)) / ((∑ i, (x i : ℝ)) + ∑ i, ((k : ℝ) - x i)) ∈ Icc 0 1 ∧ _ at H
  rw [← htotal, ← hSr] at H
  have hF : (F : ℝ) = ∏ i, Discrete4Hyper.binomialFace k (x i) p := by
    unfold F Discrete4Hyper.binomialFace
    push_cast
    rfl
  have hcrit : (∃ v ∈ D, IsMaxOn L D v) ↔ ∃ v ∈ D, (F : ℝ) ≤ L v := by
    rw [hF]
    exact Base7Hyper.held_draw_attains_iff hh x k hx H.1 H.2
  obtain ⟨B, P, hB, hP⟩ := held_draw_affine_tail_table hh k x hx hS hT F
  refine ⟨B, P, ⟨hB, hP⟩, ?_, ?_⟩
  · apply hcrit.trans
    constructor
    · rintro ⟨⟨m, N⟩, hv, hvF⟩
      by_cases hN : N < B
      · exact Or.inl ⟨N, hN, m, hv, hvF⟩
      have hN' : B ≤ N := le_of_not_gt hN
      have hm : m ∈ compositionDomain N k x := ⟨hv.1, fun i ↦ (hv.2.2 i).2.2⟩
      obtain ⟨u, hu, hslice⟩ := composition_maximizers x hh (show 0 < k by
        by_contra! H
        have : k = 0 := by omega
        have hx0 (i : Fin h) : x i = 0 := by have := hx i; omega
        simp [hx0] at hS) hv.2.1 ⟨m, hm⟩
      have hw := (hslice u).mpr (Or.inl rfl)
      obtain ⟨z, hz, hrel⟩ := hB N hN' u hw.1 hw.2
      have hcompat (i : Fin h) : Compatible u N k (x i) :=
        ⟨hu.1, hv.2.1, (hu.2 i).1, (hu.2 i).2⟩
      have hf : (F : ℝ) ≤ likelihood u N k x := hvF.trans (hw.2 hm)
      refine Or.inr ⟨z, hz, residue_eligible z hd ⟨u, hrel.symm⟩, ?_⟩
      rcases hf.lt_or_eq with hf | he
      · exact Or.inl ((hP N hN' u z hz hrel hcompat).1.mp hf)
      · exact Or.inr ((hP N hN' u z hz hrel hcompat).2.1.mp he.symm)
    · rintro (⟨N, -, m, hv, hval⟩ | ⟨e, he, ⟨j, -, hj⟩, hsign⟩)
      · exact ⟨(m, N), hv, hval⟩
      · obtain ⟨N, hN, m, hkn, hcomp, hrel⟩ := eligible_ray_has_tail x hx ha had e j hj B
        have hm : m ≤ N := (hcomp ⟨0, hh⟩).1
        refine ⟨(m, N), ⟨hm, hkn, hcomp⟩, ?_⟩
        rcases hsign with hsign | hsign
        · exact ((hP N hN m e he hrel hcomp).1.mpr hsign).le
        · exact ((hP N hN m e he hrel hcomp).2.1.mpr hsign).ge
  · intro hbound
    obtain ⟨A, N, _, hcomp, _, hlim⟩ :=
      Discrete4Hyper.held_draw_reaches_binomial_face x k hx H.1
    rw [← hF] at hlim
    intro v hv
    constructor
    · intro hm
      have he : L v = (F : ℝ) := (hbound v hv).antisymm (le_of_tendsto' hlim fun t ↦
        hm (a := (A t, N t)) ⟨(hcomp t ⟨0, hh⟩).1, (hcomp t ⟨0, hh⟩).2.1, hcomp t⟩)
      by_cases hN : v.2 < B
      · exact Or.inl ⟨hN, he⟩
      have hN' : B ≤ v.2 := le_of_not_gt hN
      have hd : v.1 ∈ compositionDomain v.2 k x :=
        ⟨hv.1, fun i ↦ (hv.2.2 i).2.2⟩
      have hMax : IsMaxOn (fun m ↦ likelihood m v.2 k x) (compositionDomain v.2 k x) v.1 :=
        fun m hD ↦ hm (a := (m, v.2)) ⟨hD.1, hv.2.1,
          fun i ↦ ⟨hD.1, hv.2.1, (hD.2 i).1, (hD.2 i).2⟩⟩
      obtain ⟨e, he', hrel⟩ := hB v.2 hN' v.1 hd hMax
      exact Or.inr ⟨hN', e, he', hrel, (hP v.2 hN' v.1 e he' hrel hv.2.2).2.1.mp he⟩
    · intro he
      have hech : L v = (F : ℝ) := by
        rcases he with ⟨_, hvF⟩ | ⟨hN, e, he, hrel, hz⟩
        · exact hvF
        · exact (hP v.2 hN v.1 e he hrel hv.2.2).2.1.mpr hz
      exact fun q hq ↦ (hbound q hq).trans_eq hech.symm

/-- Atlas hyper / k / criterion and uniqueness. The
finite prefix and the same rational ray table decide attainment and
retain all equality rays, with the deterministic and binary cases. -/
theorem held_draw {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    (((∀ i, x i = 0) ∨ (∀ i, x i = k)) → ∃ v ∈ D, IsMaxOn L D v) ∧
    (∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
      ((∀ N ≥ B, ∀ m ∈ compositionDomain N k x,
        IsMaxOn (fun v ↦ likelihood v N k x) (compositionDomain N k x) m →
        ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
      ∀ N ≥ B, ∀ (m : ℕ) (e : ℤ), e ∈ E → (d : ℤ) * m = (a : ℤ) * N + e →
        (∀ i, Compatible m N k (x i)) →
        (((F : ℝ) < likelihood m N k x ↔ 0 < (P e).leadingCoeff) ∧
         (likelihood m N k x = (F : ℝ) ↔ P e = 0) ∧
         (likelihood m N k x < (F : ℝ) ↔ (P e).leadingCoeff < 0))) ∧
      ((∃ v ∈ D, IsMaxOn L D v) ↔
        (∃ N < B, ∃ m, (m, N) ∈ D ∧ (F : ℝ) ≤ L (m, N)) ∨
        (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
          (0 < (P e).leadingCoeff ∨ P e = 0))) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∀ v ∈ D, IsMaxOn L D v ↔
        (v.2 < B ∧ L v = (F : ℝ)) ∨
        (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) → (∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
      let box := {v ∈ D | v.2 < C}
      ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible v.1 v.2 1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d)) := by
  intro a d E D L F
  have W := Base7bHyperResidue.held_draw_winners hh k x hx
  refine ⟨(held_draw_finite_test hh k x hx).1, W.1, ?_, ?_, W.2.2⟩
  · rintro ⟨i, hi⟩ ⟨j, hj⟩
    have hS : 0 < ∑ i, (x i : ℝ) :=
      (Nat.cast_pos.mpr hi).trans_le (Finset.single_le_sum
        (fun i _ ↦ Nat.cast_nonneg (x i)) (Finset.mem_univ i))
    have hT : 0 < ∑ i, ((k : ℝ) - x i) :=
      (sub_pos.mpr (by exact_mod_cast hj : (x j : ℝ) < k)).trans_le (Finset.single_le_sum
        (f := fun i ↦ ((k : ℝ) - x i))
        (fun i _ ↦ sub_nonneg.mpr (by exact_mod_cast hx i)) (Finset.mem_univ j))
    exact draw_interior hh k x hx hS hT
  · rintro ⟨i, hi⟩ ⟨j, hj⟩
    have hS : 0 < ∑ i, (x i : ℝ) :=
      (Nat.cast_pos.mpr hi).trans_le (Finset.single_le_sum
        (fun i _ ↦ Nat.cast_nonneg (x i)) (Finset.mem_univ i))
    have hT : 0 < ∑ i, ((k : ℝ) - x i) :=
      (sub_pos.mpr (by exact_mod_cast hj : (x j : ℝ) < k)).trans_le (Finset.single_le_sum
        (f := fun i ↦ ((k : ℝ) - x i))
        (fun i _ ↦ sub_nonneg.mpr (by exact_mod_cast hx i)) (Finset.mem_univ j))
    exact (held_draw_interior_winners hh k x hx hS hT).1

private theorem compatible_swap (m N k c : ℕ) :
    Compatible k N m c ↔ Compatible m N k c := by
  unfold Compatible
  omega

/-- Atlas hyper / m / criterion and uniqueness. The design swap
transfers the full table, winner test and binary ray. -/
theorem held_mark {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible k v.2 v.1 (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood k v.2 v.1 x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    (((∀ i, x i = 0) ∨ (∀ i, x i = k)) → ∃ v ∈ D, IsMaxOn L D v) ∧
    (∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
      (c = 0 ∧ (v.1 = 0 ∨ k = 0)) ∨ (v.1 = v.2 ∧ k = c) ∨ (k = v.2 ∧ v.1 = c)) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) → ∃ (B : ℕ) (P : ℤ → ℚ[X]),
      ((∀ N ≥ B, ∀ m ∈ compositionDomain N k x,
        IsMaxOn (fun v ↦ likelihood k N v x) (compositionDomain N k x) m →
        ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
      ∀ N ≥ B, ∀ (m : ℕ) (e : ℤ), e ∈ E → (d : ℤ) * m = (a : ℤ) * N + e →
        (∀ i, Compatible k N m (x i)) →
        (((F : ℝ) < likelihood k N m x ↔ 0 < (P e).leadingCoeff) ∧
         (likelihood k N m x = (F : ℝ) ↔ P e = 0) ∧
         (likelihood k N m x < (F : ℝ) ↔ (P e).leadingCoeff < 0))) ∧
      ((∃ v ∈ D, IsMaxOn L D v) ↔
        (∃ N < B, ∃ m, (m, N) ∈ D ∧ (F : ℝ) ≤ L (m, N)) ∨
        (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
          (0 < (P e).leadingCoeff ∨ P e = 0))) ∧
      ((∀ v ∈ D, L v ≤ (F : ℝ)) → ∀ v ∈ D, IsMaxOn L D v ↔
        (v.2 < B ∧ L v = (F : ℝ)) ∨
        (B ≤ v.2 ∧ ∃ e ∈ E, (d : ℤ) * v.1 = (a : ℤ) * v.2 + e ∧ P e = 0))) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) → (∃ v ∈ D, (F : ℝ) < L v) → ∃ C : ℕ,
      let box := {v ∈ D | v.2 < C}
      ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let D₀ := {v : ℕ × ℕ | ∀ i, Compatible 1 v.2 v.1 (y i)}
     let L₀ := fun v : ℕ × ℕ ↦ likelihood 1 v.2 v.1 y
     (∀ v ∈ D₀, IsMaxOn L₀ D₀ v ↔ 2 * v.1 = v.2) ∧
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d)) := by
  intro a d E D L F
  have hD : D = {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)} := by
    ext v
    simp only [D, mem_ofPred_eq, compatible_swap]
  have hL : L = (fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x) :=
    funext fun v ↦ likelihood_swap k v.2 v.1 x
  have hl (N m : ℕ) : likelihood k N m x = likelihood m N k x := likelihood_swap k N m x
  have h := Base7bHyperResidue.held_mark_winners hh k x hx
  refine ⟨?_, ?_, ?_, ?_, h.2.2⟩
  · simpa only [hD, hL] using (held_draw hh k x hx).1
  · simpa only [hD, hL] using (held_draw hh k x hx).2.1
  · simpa only [hD, hL, compatible_swap, hl] using (held_draw hh k x hx).2.2.1
  · simpa only [hD, hL] using (held_draw hh k x hx).2.2.2.1

end UnivariateML.J4Hyper
end
