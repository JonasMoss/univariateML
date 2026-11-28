module

public import UnivariateML.Family.J3Hypergeometric
public import UnivariateML.Family.Base7bHyperResidue
public import UnivariateML.Family.Base7bHyper
public import UnivariateML.Family.Base7bHyperBinary

import Mathlib.Tactic.Push

set_option linter.style.header false

/-!
# Hypergeometric grid and residue comparisons

The finite prefix and residue tests characterize the sets mathematically.
For all-free positive-mean samples this module assembles the constant
and underdispersion branches. The cutoff at or above Poisson dispersion
is a separate obligation.
-/

@[expose] public section

open Set Filter UnivariateML.Hypergeometric Polynomial
open scoped BigOperators

namespace UnivariateML.D6Hypergeometric

variable {h : ℕ}

/-- The rational value used to compare feasible slice candidates. -/
private def rationalHeight (K N k : ℕ) (x : Fin h → ℕ) : ℚ :=
  ∏ i, (K.choose (x i) : ℚ) * (N-K).choose (k-x i) / N.choose k

private theorem rationalHeight_cast {K N k : ℕ} {x : Fin h → ℕ}
    (hx : ∀ i, Compatible K N k (x i)) :
    (rationalHeight K N k x : ℝ) = likelihood K N k x := by
  unfold rationalHeight likelihood
  push_cast
  exact Finset.prod_congr rfl fun i _ ↦ (mass_choose (hx i)).symm

/-- The finite fixed-population crossing candidates compared in rational arithmetic. -/
theorem held_population (N : ℕ) (x : Fin h → ℕ) (hh : 0 < h) :
    let D := {q : ℕ × ℕ | q.2 ≤ N ∧ q.1 ∈ compositionDomain N q.2 x}
    let L := fun q : ℕ × ℕ ↦ likelihood q.1 N q.2 x
    let S := {q ∈ D | IsMaxOn (fun k ↦ likelihood k N q.2 x)
      (compositionDomain N q.2 x) q.1}
    let W := fun (B : ℕ) {m : ℕ} (y : Fin m → ℕ) ↦
      let E := {q : ℕ × ℕ | q.2 ≤ B ∧ q.1 ∈ compositionDomain B q.2 y}
      {p ∈ E | IsMaxOn (fun q : ℕ × ℕ ↦ likelihood q.1 B q.2 y) E p}
    let Q := fun q : ℕ × ℕ ↦ ∏ i, (q.1.choose (x i) : ℚ) *
      (N-q.1).choose (q.2-x i) / N.choose q.2
    S.Finite ∧
    {p ∈ D | IsMaxOn L D p} = {p ∈ S | IsMaxOn Q S p} ∧
    (∀ p ∈ D, p ∈ S ↔ p.2 = 0 ∨
      ((p.1 + 1 ∈ compositionDomain N p.2 x → compositionRatio p.1 N p.2 x ≤ 1) ∧
        (∀ i ∈ compositionDomain N p.2 x, i + 1 = p.1 →
          1 ≤ compositionRatio i N p.2 x))) ∧
    W 3 (![0, 1] : Fin 2 → ℕ) = {(1, 1), (1, 2), (2, 1)} ∧
    W 5 (![0, 1, 1, 1, 1] : Fin 5 → ℕ) = {(1, 4), (4, 1)} := by
  intro D L S W Q
  obtain ⟨he, hc, h3, h5⟩ := J3Hypergeometric.held_population N x hh
  refine ⟨?_, ?_, hc, h3, h5⟩
  · apply ((finite_Iic N).prod (finite_Iic N)).subset
    intro p hp
    exact ⟨hp.1.2.1, hp.1.1⟩
  · rw [show {p ∈ D | IsMaxOn L D p} = {p ∈ S | IsMaxOn L S p} from he]
    ext p
    change (p ∈ S ∧ IsMaxOn L S p) ↔ p ∈ S ∧ IsMaxOn Q S p
    refine and_congr_right fun hp ↦ ?_
    have hq (v) (hv : v ∈ S) : (Q v : ℝ) = L v := by
      apply rationalHeight_cast
      intro i
      exact ⟨hv.1.2.1, hv.1.1, (hv.1.2.2 i).1, (hv.1.2.2 i).2.1,
        (hv.1.2.2 i).2.2⟩
    constructor <;> intro hm v hv
    · have H : L v ≤ L p := hm hv
      rw [← hq v hv, ← hq p hp] at H
      exact_mod_cast H
    · change L v ≤ L p
      rw [← hq v hv, ← hq p hp]
      exact_mod_cast (show Q v ≤ Q p from hm hv)

/-- The full held-count population classification, including capped and flat branches. -/
theorem held_counts {K n : ℕ} (x : Fin h → ℕ) (hh : 0 < h) :
    let D := populationDomain K n x
    let L := fun N ↦ likelihood K N n x
    let W := {j ∈ D | IsMaxOn L D j}
    (W.Nonempty ↔ (∀ i, x i ≤ K ∧ x i ≤ n) ∧
      (K = 0 ∨ n = 0 ∨ ∃ i, 0 < x i)) ∧
    ((K = 0 ∨ n = 0) → W = D ∧
      ∀ B, {j ∈ D ∩ Iic B | IsMaxOn L (D ∩ Iic B) j} = D ∩ Iic B) ∧
    (0 < K → 0 < n → (∀ i, x i = 0) →
      W = ∅ ∧ ∀ B ∈ D, {j ∈ D ∩ Iic B | IsMaxOn L (D ∩ Iic B) j} = {B}) ∧
    (0 < K → 0 < n → (∀ i, x i ≤ K ∧ x i ≤ n) → (∃ i, 0 < x i) →
      (∃ k ∈ D, W = {j | j = k ∨ j = k + 1 ∧ populationRatio K k n x = 1}) ∧
      ∀ j, j ∈ W ↔ j ∈ D ∧ populationRatio K j n x ≤ 1 ∧
        (∀ i ∈ D, i + 1 = j → 1 ≤ populationRatio K i n x)) ∧
    (0 < K → 0 < n → ∀ B j, j ∈ D ∩ Iic B →
      (IsMaxOn L (D ∩ Iic B) j ↔
        (j < B → populationRatio K j n x ≤ 1) ∧
        (∀ i ∈ D, i + 1 = j → 1 ≤ populationRatio K i n x))) ∧
    (let y : Fin 1 → ℕ := ![1]
     let E := populationDomain 2 2 y
     {j ∈ E | IsMaxOn (fun N ↦ likelihood 2 N 2 y) E j} = {3, 4}) :=
  J3Hypergeometric.held_counts x hh

/-- The held-draw attainment test and the entire maximizing set in one statement. -/
theorem held_draw {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible v.1 v.2 k (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood v.1 v.2 k x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    ((((∀ i, x i = 0) ∨ (∀ i, x i = k)) → ∃ v ∈ D, IsMaxOn L D v) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, IsMaxOn L D v) ↔
          (∃ N < B, ∃ m, (m, N) ∈ D ∧ (F : ℝ) ≤ L (m, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            (0 < (P e).leadingCoeff ∨ P e = 0))))) ∧
    ((∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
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
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d))) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        (∀ N ≥ B, ∀ m ∈ compositionDomain N k x,
          IsMaxOn (fun j ↦ L (j,N)) (compositionDomain N k x) m →
          ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
        ∀ N ≥ B, ∀ (m : ℕ) (e : ℤ), e ∈ E →
          (d : ℤ) * m = (a : ℤ) * N + e → (m,N) ∈ D →
          (((F : ℝ) < L (m,N) ↔ 0 < (P e).leadingCoeff) ∧
           (L (m,N) = (F : ℝ) ↔ P e = 0) ∧
           (L (m,N) < (F : ℝ) ↔ (P e).leadingCoeff < 0))) := by
  intro a d E D L F
  refine ⟨Base7bHyperResidue.held_draw_finite_test hh k x hx,
    Base7bHyperResidue.held_draw_winners hh k x hx, ?_⟩
  rintro ⟨i, hi⟩ ⟨j, hj⟩
  have hS : 0 < ∑ i, (x i : ℝ) :=
    (Nat.cast_pos.mpr hi).trans_le
      (Finset.single_le_sum (fun t _ ↦ Nat.cast_nonneg (x t)) (Finset.mem_univ i))
  have hT : 0 < ∑ i, ((k : ℝ) - x i) :=
    (sub_pos.mpr (by exact_mod_cast hj : (x j : ℝ) < k)).trans_le
      (Finset.single_le_sum (f := fun t ↦ ((k : ℝ) - x t))
        (fun t _ ↦ sub_nonneg.mpr (by exact_mod_cast hx t)) (Finset.mem_univ j))
  obtain ⟨B,P,ht,hP⟩ := Base7bHyperResidue.held_draw_affine_tail_table hh k x hx hS hT F
  exact ⟨B,P,ht,fun N hN m e he hr hd ↦ hP N hN m e he hr hd.2.2⟩

/-- The held-mark attainment test and the entire maximizing set in one statement. -/
theorem held_mark {h : ℕ} (hh : 0 < h) (k : ℕ) (x : Fin h → ℕ)
    (hx : ∀ i, x i ≤ k) :
    let a : ℕ := ∑ i, x i
    let d := h * k
    let E := Finset.Icc (-((d * (k + 3) : ℕ) : ℤ)) ((d * (k + 3) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | v.1 ≤ v.2 ∧ k ≤ v.2 ∧ ∀ i, Compatible k v.2 v.1 (x i)}
    let L := fun v : ℕ × ℕ ↦ likelihood k v.2 v.1 x
    let F : ℚ := ∏ i, (k.choose (x i) : ℚ) * ((a : ℚ) / d) ^ x i *
      (1 - (a : ℚ) / d) ^ (k - x i)
    ((((∀ i, x i = 0) ∨ (∀ i, x i = k)) → ∃ v ∈ D, IsMaxOn L D v) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        ((∃ v ∈ D, IsMaxOn L D v) ↔
          (∃ N < B, ∃ m, (m, N) ∈ D ∧ (F : ℝ) ≤ L (m, N)) ∨
          (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧
            (0 < (P e).leadingCoeff ∨ P e = 0))))) ∧
    ((∀ c : ℕ, (∀ i, x i = c) → ∀ v ∈ D, IsMaxOn L D v ↔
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
     ∀ d > 0, (d, 2 * d) ∈ D₀ ∧ IsMaxOn L₀ D₀ (d, 2 * d))) ∧
    ((∃ i, 0 < x i) → (∃ i, x i < k) →
      ∃ (B : ℕ) (P : ℤ → ℚ[X]),
        (∀ N ≥ B, ∀ m ∈ compositionDomain N k x,
          IsMaxOn (fun j ↦ L (j,N)) (compositionDomain N k x) m →
          ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
        ∀ N ≥ B, ∀ (m : ℕ) (e : ℤ), e ∈ E →
          (d : ℤ) * m = (a : ℤ) * N + e → (m,N) ∈ D →
          (((F : ℝ) < L (m,N) ↔ 0 < (P e).leadingCoeff) ∧
           (L (m,N) = (F : ℝ) ↔ P e = 0) ∧
           (L (m,N) < (F : ℝ) ↔ (P e).leadingCoeff < 0))) := by
  intro a d E D L F
  refine ⟨Base7bHyperResidue.held_mark_finite_test hh k x hx,
    Base7bHyperResidue.held_mark_winners hh k x hx, ?_⟩
  intro hS hT
  obtain ⟨B,P,ht,hP⟩ := (held_draw hh k x hx).2.2 hS hT
  refine ⟨B,P,?_,?_⟩
  · intro N hN m hm hbest
    apply ht N hN m hm
    have hs : (fun j ↦ likelihood j N k x) = fun j ↦ likelihood k N j x :=
      funext fun j ↦ likelihood_swap _ _ _ _
    rw [hs]
    exact hbest
  · intro N hN m e he hr hd
    have hc (i : Fin h) : Compatible m N k (x i) := by
      have h := hd.2.2 i
      unfold Compatible at h ⊢
      omega
    have H := hP N hN m e he hr ⟨hd.1,hd.2.1,hc⟩
    change (_ < likelihood k N m x ↔ _) ∧
      (likelihood k N m x = _ ↔ _) ∧ (likelihood k N m x < _ ↔ _)
    rw [likelihood_swap k]
    exact H

private theorem likelihood_le_one {K N k : ℕ} {x : Fin h → ℕ}
    (hx : ∀ i, Compatible K N k (x i)) : likelihood K N k x ≤ 1 := by
  unfold likelihood
  refine Finset.prod_le_one₀ (fun i _ ↦ ?_) (fun i _ ↦ ?_)
  · rw [mass_choose (hx i)]
    positivity
  · have hc := hx i
    rw [mass_choose hc, div_le_iff₀ (Nat.cast_pos.mpr (Nat.choose_pos hc.2.1)), one_mul]
    have hm : (x i, k-x i) ∈ Finset.antidiagonal k := by
      rw [Finset.mem_antidiagonal, Nat.add_sub_of_le hc.2.2.2.1]
    have he : K + (N-K) = N := Nat.add_sub_of_le hc.1
    exact_mod_cast (show K.choose (x i) * (N-K).choose (k-x i) ≤ N.choose k from by
      conv_rhs => rw [← he, Nat.add_choose_eq]
      exact Finset.single_le_sum
        (f := fun ij : ℕ × ℕ ↦ K.choose ij.1 * (N-K).choose ij.2)
        (fun _ _ ↦ Nat.zero_le _) hm)

/-- Exact saturation on constants and the two labeled even-population rays
for the mixed pair. -/
theorem all_free_saturated {h : ℕ} (hh : 0 < h) (c : ℕ) :
    let x : Fin h → ℕ := fun _ ↦ c
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let W := {p ∈ D | IsMaxOn L D p}
    W.Nonempty ∧
    W = {p ∈ D | (c = 0 ∧ (p.1 = 0 ∨ p.2.2 = 0)) ∨
      (p.1 = p.2.1 ∧ p.2.2 = c) ∨ (p.2.2 = p.2.1 ∧ p.1 = c)} ∧
    (let y : Fin 2 → ℕ := fun i ↦ i.val
     let E := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (y i)}
     let K := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 y
     (∀ p ∈ E, IsMaxOn K E p ↔
       (p.2.2 = 1 ∧ 2 * p.1 = p.2.1) ∨ (p.1 = 1 ∧ 2 * p.2.2 = p.2.1)) ∧
     ∀ d > 0, (d, 2 * d, 1) ∈ E ∧ IsMaxOn K E (d, 2 * d, 1) ∧
       (1, 2 * d, d) ∈ E ∧ IsMaxOn K E (1, 2 * d, d)) := by
  intro x D L W
  obtain ⟨hs, hm⟩ := Discrete4Hyper.constant_attains_saturated (h := h) c
  have hd : (c,c,c) ∈ D := fun _ ↦
    ⟨le_rfl, le_rfl, le_rfl, le_rfl, le_rfl⟩
  refine ⟨⟨(c,c,c),hd,fun p _ ↦ hm p.1 p.2.1 p.2.2⟩, ?_,
    Base7bHyperBinary.binary_pair_even_population⟩
  ext p
  change (p ∈ D ∧ IsMaxOn L D p) ↔ p ∈ D ∧ _
  refine and_congr_right fun hp ↦ ?_
  have hsat : L p = 1 ↔ (c = 0 ∧ (p.1 = 0 ∨ p.2.2 = 0)) ∨
      (p.1 = p.2.1 ∧ p.2.2 = c) ∨ (p.2.2 = p.2.1 ∧ p.1 = c) := by
    have H := Discrete4Hyper.constant_saturated_iff
      (K := p.1) (N := p.2.1) (k := p.2.2) (c := c) hh
    exact H.trans (by simp [(hp ⟨0,hh⟩).1, (hp ⟨0,hh⟩).2.1])
  constructor
  · intro h
    apply hsat.mp
    have hle : L p ≤ L (c,c,c) := hm _ _ _
    exact (hle.antisymm (h hd)).trans hs
  · intro h q _
    have htop := hsat.mpr h
    exact (hm q.1 q.2.1 q.2.2).trans_eq (hs.trans htop.symm)

/-- The small-design slice comparison below Poisson dispersion. The
overdispersed growing-corner exclusion is a separate question. -/
theorem all_free_underdispersion {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) (hv : BinomialSize.variance x < BinomialSize.mean x) :
    let μ := BinomialSize.mean x
    let D := {p : ℕ × ℕ × ℕ | ∀ i, Compatible p.1 p.2.1 p.2.2 (x i)}
    let L := fun p : ℕ × ℕ × ℕ ↦ likelihood p.1 p.2.1 p.2.2 x
    let W := {p ∈ D | IsMaxOn L D p}
    ∃ d ∈ BinomialSize.feasible x, ∃ S : ℕ,
      let F := ∏ i, Discrete4Hyper.binomialFace d (x i) (μ / d)
      let A := {p ∈ D | min p.1 p.2.2 < S}
      let Aₛ := fun j : ℕ ↦ {p ∈ D | p.1 = j ∨ p.2.2 = j}
      let H := {y : ℝ | ∃ j < S, (Aₛ j).Nonempty ∧ y = sSup (L '' Aₛ j)}
      IsMaxOn (BinomialSize.profile x) (BinomialSize.feasible x) d ∧
      (∏ i, μ ^ x i / (x i).factorial * Real.exp (-μ)) < F ∧ H.Finite ∧
      sSup (L '' D) = max F (sSup H) ∧
      W = {p ∈ A | L p = max F (sSup H)} := by
  intro μ D L W
  obtain ⟨d, hd, S₀, hbin, hPois, hcut₀⟩ := Base7bHyper.underdispersion_corner_cutoff hh x hX hv
  let F := ∏ i, Discrete4Hyper.binomialFace d (x i) (μ / d)
  let S := max S₀ (d+1)
  let A := {p ∈ D | min p.1 p.2.2 < S}
  have hcut K N k (hK : S ≤ K) (hk : S ≤ k) (hp : ∀ i, Compatible K N k (x i)) :=
    hcut₀ K N k ((le_max_left _ _).trans hK) ((le_max_left _ _).trans hk) hp
  have hbound : BddAbove (L '' D) := ⟨1, by
    rintro _ ⟨⟨K,N,k⟩, hp, rfl⟩
    exact likelihood_le_one hp⟩
  have hsub : A ⊆ D := fun _ hp ↦ hp.1
  have hF : F ≤ sSup (L '' D) := by
    have hμ : 0 ≤ μ := by unfold μ BinomialSize.mean; positivity
    have hdμ : μ ≤ d := Discrete.avg_le x hd
    have hdp : (0 : ℝ) < d := by
      have hh' : (0 : ℝ) < h := by exact_mod_cast hh
      have hx' : (0 : ℝ) < ∑ i, (x i : ℝ) := by exact_mod_cast hX
      exact (div_pos hx' hh').trans_le hdμ
    have hp : μ / d ∈ Icc (0 : ℝ) 1 :=
      ⟨div_nonneg hμ hdp.le, (div_le_one hdp).mpr hdμ⟩
    obtain ⟨K,N,_,hcomp,_,hlim⟩ := Discrete4Hyper.held_draw_reaches_binomial_face x d hd hp
    exact le_of_tendsto' hlim fun j ↦
      le_csSup hbound ⟨(K j,N j,d), hcomp j, rfl⟩
  have hDne : D.Nonempty := by
    let b := Finset.univ.sup x
    refine ⟨(b,2*b,b), fun i ↦ ?_⟩
    change Compatible b (2*b) b (x i)
    have hi : x i ≤ b := Finset.le_sup (Finset.mem_univ i)
    exact ⟨by omega, by omega, hi, hi, by omega⟩
  have hAne : A.Nonempty := by
    refine ⟨(d,2*d,d), ?_, ?_⟩
    · intro i
      change Compatible d (2*d) d (x i)
      exact ⟨by omega, by omega, hd i, hd i, by omega⟩
    · change min d d < S
      rw [min_self]
      exact (Nat.lt_succ_self d).trans_le (le_max_right _ _)
  have hAcap : BddAbove (L '' A) := hbound.mono (Set.image_mono hsub)
  let Aₛ := fun j : ℕ ↦ {p ∈ D | p.1 = j ∨ p.2.2 = j}
  let hs := fun j ↦ sSup (L '' Aₛ j)
  let H := {y : ℝ | ∃ j < S, (Aₛ j).Nonempty ∧ y = hs j}
  have hfinite : H.Finite := by
    apply ((finite_Iio S).image hs).subset
    rintro y ⟨j,hj,_,rfl⟩
    exact ⟨j,hj,rfl⟩
  have hAs {j : ℕ} (hj : j < S) : Aₛ j ⊆ A := by
    rintro p ⟨hp,h | h⟩
    · exact ⟨hp,(min_le_left _ _).trans_lt (h.symm ▸ hj)⟩
    · exact ⟨hp,(min_le_right _ _).trans_lt (h.symm ▸ hj)⟩
  have hcover {p : ℕ × ℕ × ℕ} (hp : p ∈ A) : ∃ j < S, p ∈ Aₛ j := by
    rcases le_total p.1 p.2.2 with h | h
    · exact ⟨p.1, (min_eq_left h) ▸ hp.2, hp.1, Or.inl rfl⟩
    · exact ⟨p.2.2, (min_eq_right h) ▸ hp.2, hp.1, Or.inr rfl⟩
  have hHne : H.Nonempty := by
    obtain ⟨p,hp⟩ := hAne
    obtain ⟨j,hj,hpj⟩ := hcover hp
    exact ⟨hs j, j, hj, ⟨p,hpj⟩, rfl⟩
  have hsSup : sSup (L '' A) = sSup H := by
    apply le_antisymm
    · apply csSup_le (hAne.image L)
      rintro _ ⟨p,hp,rfl⟩
      obtain ⟨j,hj,hpj⟩ := hcover hp
      exact (le_csSup (hAcap.mono (Set.image_mono (hAs hj))) ⟨p,hpj,rfl⟩).trans
        (le_csSup hfinite.bddAbove ⟨j,hj,⟨p,hpj⟩,rfl⟩)
    · apply csSup_le hHne
      rintro _ ⟨j,hj,hjne,rfl⟩
      exact csSup_le (hjne.image L) (fun _ hy ↦ le_csSup hAcap (Set.image_mono (hAs hj) hy))
  have hheight : sSup (L '' D) = max F (sSup (L '' A)) := by
    apply le_antisymm
    · apply csSup_le (hDne.image L)
      rintro _ ⟨p, hp, rfl⟩
      by_cases ha : p ∈ A
      · exact (le_csSup hAcap ⟨p,ha,rfl⟩).trans (le_max_right _ _)
      · have hm : S ≤ min p.1 p.2.2 := by
          exact le_of_not_gt (fun h ↦ ha ⟨hp,h⟩)
        exact (hcut p.1 p.2.1 p.2.2 (hm.trans (min_le_left _ _))
          (hm.trans (min_le_right _ _)) hp).le.trans (le_max_left _ _)
    · exact max_le hF (csSup_le (hAne.image L) (fun _ hy ↦
        le_csSup hbound (Set.image_mono hsub hy)))
  refine ⟨d,hd,S,hbin,hPois,hfinite,hheight.trans (congrArg (max F) hsSup),?_⟩
  ext p
  change (p ∈ D ∧ IsMaxOn L D p) ↔ p ∈ A ∧ L p = max F (sSup H)
  rw [← hsSup, ← hheight]
  constructor
  · rintro ⟨hp,hm⟩
    have he : L p = sSup (L '' D) := ((hm.isLUB hp).csSup_eq (hDne.image L)).symm
    refine ⟨⟨hp, ?_⟩, he⟩
    by_contra! hh'
    exact ((hcut _ _ _ (hh'.trans (min_le_left _ _)) (hh'.trans (min_le_right _ _)) hp).not_ge
      (show F ≤ L p by rwa [he]))
  · rintro ⟨hp,hv⟩
    exact ⟨hp.1, fun q hq ↦ hv.symm ▸ le_csSup hbound ⟨q,hq,rfl⟩⟩

end UnivariateML.D6Hypergeometric

end
