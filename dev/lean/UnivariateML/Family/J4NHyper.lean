module

public import UnivariateML.Family.Base7bNHyperResidue
public import UnivariateML.Family.Discrete

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Exact fixed-stop and all-free negative hypergeometric comparisons. -/

@[expose] public section

namespace UnivariateML.J4NHyper

open Set Filter Real
open scoped Topology

open Base7bNHyperResidue Polynomial

private theorem tail_residue {a d N : ℕ} (e : ℤ) (hd : 0 < d)
    (h : (d : ℤ) ∣ (a : ℤ) * N + e) :
    ∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e := by
  refine ⟨N % d, Nat.mod_lt _ hd, ?_⟩
  have H : (N % d : ℕ) + d * (N / d) = N := Nat.mod_add_div _ _
  have H' : ((N % d : ℕ) : ℤ) + (d : ℤ) * ((N / d : ℕ) : ℤ) = N := by exact_mod_cast H
  have hsub : (d : ℤ) ∣ (a : ℤ) * (d : ℤ) * ((N / d : ℕ) : ℤ) :=
    ⟨(a : ℤ) * ((N / d : ℕ) : ℤ), by ring⟩
  convert dvd_sub h hsub using 1
  linear_combination (a : ℤ) * H'

private theorem compatible_tail {h a d r : ℕ} (hr : 0 < r) (y : Fin h → ℕ)
    (ha : 0 < a) (had : a < d) (e : ℤ) (j : ℕ)
    (hj : (d : ℤ) ∣ (a : ℤ) * j + e) (B : ℕ) :
    ∃ N ≥ B, ∃ m : ℕ, (∀ i, Discrete4NHyper.Compatible N m r (r + y i)) ∧
      (d : ℤ) * m = (a : ℤ) * N + e := by
  obtain ⟨q, hq⟩ := hj
  let Y := NegHypergeometric.maxBlackDraws y
  let W := max r Y
  let c : ℕ := B + e.natAbs + d * W + 1
  let N := j + d * c
  let M : ℤ := q + (a : ℤ) * c
  have hd : 0 < d := ha.trans had
  have hcN : c ≤ N := by
    calc
      c = 1 * c := (one_mul c).symm
      _ ≤ d * c := Nat.mul_le_mul_right c hd
      _ ≤ N := Nat.le_add_left _ _
  have hBN : B ≤ N := (by dsimp [c]; omega : B ≤ c).trans hcN
  have hN : e.natAbs + d * W ≤ N := (by dsimp [c]; omega : e.natAbs + d * W ≤ c).trans hcN
  have hN' : (e.natAbs : ℤ) + d * W ≤ (N : ℤ) := by exact_mod_cast hN
  have hM : (d : ℤ) * M = (a : ℤ) * N + e := by
    dsimp [M, N]
    linear_combination -hq
  have hE₁ : -(e.natAbs : ℤ) ≤ e := by omega
  have hE₂ : e ≤ (e.natAbs : ℤ) := by omega
  have ha' : (1 : ℤ) ≤ a := by exact_mod_cast ha
  have hda : (a : ℤ) + 1 ≤ d := by exact_mod_cast (Nat.succ_le_of_lt had)
  have hd' : (0 : ℤ) < d := by exact_mod_cast hd
  have hMlo : (W : ℤ) ≤ M := by
    by_contra! H
    have h₁ := mul_lt_mul_of_pos_left H hd'
    have h₂ := mul_le_mul_of_nonneg_right ha' (Int.natCast_nonneg N)
    nlinarith only [h₁, h₂, hM, hN', hE₁]
  have hMhi : M + W ≤ (N : ℤ) := by
    by_contra! H
    have h₁ := mul_lt_mul_of_pos_left H hd'
    have h₂ := mul_le_mul_of_nonneg_right hda (Int.natCast_nonneg N)
    nlinarith only [h₁, h₂, hM, hN', hE₂]
  let m := M.toNat
  have hm : (m : ℤ) = M := Int.toNat_of_nonneg ((Int.natCast_nonneg W).trans hMlo)
  have hmW : W ≤ m := by exact_mod_cast (show (W : ℤ) ≤ m by rw [hm]; exact hMlo)
  have hmN : m + W ≤ N := by exact_mod_cast (show (m : ℤ) + W ≤ N by rw [hm]; exact hMhi)
  refine ⟨N, hBN, m, fun i ↦ ?_, by rw [hm, hM]⟩
  have hYi : y i ≤ W := (Finset.le_sup (Finset.mem_univ i)).trans (le_max_right _ _)
  refine ⟨by omega, (le_max_left _ _).trans hmW, ?_⟩
  simp only [ite_eq_right hr.ne', Nat.add_sub_cancel_left]
  exact ⟨Nat.le_add_right _ _, by omega⟩

private theorem population_winner {h N r : ℕ} (hh : 0 < h) (y : Fin h → ℕ)
    {m : ℕ} (hm : ∀ i, Discrete4NHyper.Compatible N m r (r + y i)) :
    ∃ u, (∀ i, Discrete4NHyper.Compatible N u r (r + y i)) ∧
      IsMaxOn (fun u ↦ Discrete4NHyper.totalLikelihood (fun i ↦ r + y i) N u r)
        {u | ∀ i, Discrete4NHyper.Compatible N u r (r + y i)} u := by
  classical
  let D := (Finset.range (N + 1)).filter fun u ↦
    ∀ i, Discrete4NHyper.Compatible N u r (r + y i)
  have hD (u : ℕ) : u ∈ D ↔ ∀ i, Discrete4NHyper.Compatible N u r (r + y i) := by
    simp only [D, Finset.mem_filter, Finset.mem_range]
    exact ⟨And.right, fun H ↦ ⟨Nat.lt_succ_of_le (H ⟨0, hh⟩).1, H⟩⟩
  obtain ⟨u, hu, hmax⟩ := Finset.exists_max_image D
    (fun u ↦ Discrete4NHyper.totalLikelihood (fun i ↦ r + y i) N u r) ⟨m, (hD m).mpr hm⟩
  exact ⟨u, (hD u).mp hu, fun v hv ↦ hmax v ((hD v).mpr hv)⟩

private theorem compatible_likelihood_rational {h N m r : ℕ} (hr : 0 < r) (x : Fin h → ℕ)
    (hc : ∀ i, Discrete4NHyper.Compatible N m r (x i)) :
    ∃ q : ℚ, (q : ℝ) = Discrete4NHyper.totalLikelihood x N m r := by
  classical
  let q : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) *
    ((m.descFactorial r : ℚ) * ((N - m).descFactorial (x i - r) : ℚ) /
      (N.descFactorial (x i) : ℚ))
  refine ⟨q, ?_⟩
  rw [show (q : ℝ) = ∏ i, ((x i - 1).choose (r - 1) : ℝ) *
      ((m.descFactorial r : ℝ) * ((N - m).descFactorial (x i - r) : ℝ) /
        (N.descFactorial (x i) : ℝ)) by push_cast [q]; rfl]
  unfold Discrete4NHyper.totalLikelihood
  apply Finset.prod_congr rfl
  intro i _
  have H := (hc i).2.2
  rw [ite_eq_right hr.ne'] at H
  rw [Discrete4NHyper.totalMass, ite_eq_left (hc i), NegHypergeometric.mass,
    NegHypergeometric.reducedMass, Nat.add_sub_of_le (hc i).1, Nat.add_sub_of_le H.1]

/-- The affine comparison table and the resulting decision use the same witnesses. -/
private theorem positive_slice {h r : ℕ} (hh : 0 < h) (hr : 0 < r) (y : Fin h → ℕ)
    (hy : ∃ i, 0 < y i) :
    let x := fun i ↦ r + y i
    let a := h * r
    let b := ∑ i, y i
    let d := a + b
    let Z := max (NegHypergeometric.maxBlackDraws y) r + 2
    let E := Finset.Icc (-((d * (Z + 2) : ℕ) : ℤ)) ((d * (Z + 2) : ℕ) : ℤ)
    let D := {v : ℕ × ℕ | ∀ i, Discrete4NHyper.Compatible v.1 v.2 r (x i)}
    let L := fun v : ℕ × ℕ ↦ Discrete4NHyper.totalLikelihood x v.1 v.2 r
    let F : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) *
      ((a : ℚ) / d) ^ r * ((b : ℚ) / d) ^ y i
    ∃ (B : ℕ) (P : ℤ → ℚ[X]),
      ((∀ N ≥ B, ∀ m, (N,m) ∈ D → IsMaxOn (fun u ↦ L (N,u)) {u | (N,u) ∈ D} m →
        ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
      ∀ N ≥ B, ∀ m, (N,m) ∈ D → ∀ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e →
        ((F : ℝ) < L (N,m) ↔ 0 < (P e).leadingCoeff) ∧
        L (N,m) ≠ (F : ℝ) ∧
        (L (N,m) < (F : ℝ) ↔ (P e).leadingCoeff < 0)) ∧
      (let strict := (∃ N < B, ∃ m, (N, m) ∈ D ∧ (F : ℝ) < L (N, m)) ∨
        (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧ 0 < (P e).leadingCoeff)
      (strict ↔ ∃ v ∈ D, (F : ℝ) < L v) ∧
      (strict → ∃ w ∈ D, (F : ℝ) < L w ∧ ∃ C : ℕ,
        C = max (Finset.univ.sup x + 1)
          (⌊L w * ((∑ i, x i : ℕ) : ℝ) * ((Finset.univ.sup x : ℕ) : ℝ) / (L w - (F : ℝ))⌋₊ + 1) ∧
        let box := {v ∈ D | v.1 < C}
        (∃ v ∈ box, IsMaxOn L box v ∧ (F : ℝ) < L v) ∧
        ∀ v, (v ∈ D ∧ IsMaxOn L D v) ↔ v ∈ box ∧ IsMaxOn L box v) ∧
      (¬ strict → IsLUB (L '' D) (F : ℝ) ∧
        ∀ v ∈ D, IsMaxOn L D v ↔ v.1 < B ∧ L v = (F : ℝ))) := by
  classical
  intro x a b d Z E D L F
  have ha : 0 < a := Nat.mul_pos hh hr
  have hb : 0 < b := by
    obtain ⟨i, hi⟩ := hy
    exact hi.trans_le (Finset.single_le_sum (fun j _ ↦ Nat.zero_le (y j)) (Finset.mem_univ i))
  have had : a < d := Nat.lt_add_of_pos_right hb
  let p : ℚ := (a : ℚ) / d
  let G := fun t : ℝ ↦ ∏ i, ((r : ℝ) / (x i : ℕ)) * Discrete4Hyper.binomialFace (x i) r t
  obtain ⟨hp, hpF, hG⟩ := held_stop_optimized_face hh hr y hy
  change (p : ℝ) ∈ Icc 0 1 at hp
  change G (p : ℝ) = (F : ℝ) at hpF
  change IsMaxOn G (Icc 0 1) (p : ℝ) at hG
  obtain ⟨B, P, hband, hsign⟩ := held_stop_affine_tail_table hh hr y hy
  refine ⟨B, P, ⟨hband, hsign⟩, ?_⟩
  intro strict
  have hstrict : strict ↔ ∃ v ∈ D, (F : ℝ) < L v := by
    constructor
    · rintro (⟨N, -, m, hv, hval⟩ | ⟨e, he, ⟨j, -, hj⟩, hpos⟩)
      · exact ⟨(N, m), hv, hval⟩
      · obtain ⟨N, hN, m, hm, hray⟩ := compatible_tail hr y ha had e j hj B
        exact ⟨(N, m), hm, (hsign N hN m hm e he hray).1.mpr hpos⟩
    · rintro ⟨⟨N, m⟩, hm, hval⟩
      by_cases hN : N < B
      · exact Or.inl ⟨N, hN, m, hm, hval⟩
      · have hN' := le_of_not_gt hN
        obtain ⟨u, hu, hmax⟩ := population_winner hh y hm
        obtain ⟨e, he, hrel⟩ := hband N hN' u hu hmax
        exact Or.inr ⟨e, he, tail_residue e (ha.trans had) ⟨u, hrel.symm⟩,
          (hsign N hN' u hu e he hrel).1.mp (hval.trans_le (hmax hm))⟩
  refine ⟨hstrict, ?_, ?_⟩
  · intro hs
    obtain ⟨w, hw, hwval⟩ := hstrict.mp hs
    let X := Finset.univ.sup x
    let T := ∑ i, x i
    let U := (L w * (T : ℝ) * X) / (L w - (F : ℝ))
    let C := max (X + 1) (⌊U⌋₊ + 1)
    have hF₀ : 0 ≤ (F : ℝ) := by
      have hp₀ : 0 ≤ (p : ℝ) := hp.1
      have hp₁ : 0 ≤ 1 - (p : ℝ) := sub_nonneg.mpr hp.2
      rw [← hpF]
      unfold G Discrete4Hyper.binomialFace
      positivity
    have hC (N : ℕ) (hN : C ≤ N) (m : ℕ) (hm : (N, m) ∈ D) : L (N, m) < L w := by
      have hX : X < N := (Nat.lt_succ_self _).trans_le ((le_max_left _ _).trans hN)
      have hU : U < (N : ℝ) := (Nat.lt_floor_add_one U).trans_le (by
        exact_mod_cast (show ⌊U⌋₊ + 1 ≤ N from (le_max_right _ _).trans hN))
      exact held_stop_explicit_cutoff hr y (hF₀.trans_lt hwval) hwval
        (fun t ht ↦ (show G t ≤ G (p : ℝ) from hG ht).trans_eq hpF)
        N hX hU m (hm ⟨0, hh⟩).1 hm
    let S := ((Finset.range C) ×ˢ (Finset.range C)).filter fun v ↦ v ∈ D
    have hS (v : ℕ × ℕ) : v ∈ S ↔ v ∈ D ∧ v.1 < C := by
      simp only [S, Finset.mem_filter, Finset.mem_product, Finset.mem_range]
      exact ⟨fun ⟨H, hv⟩ ↦ ⟨hv, H.1⟩,
        fun ⟨hv, hvC⟩ ↦ ⟨⟨hvC, ((hv ⟨0, hh⟩).1).trans_lt hvC⟩, hv⟩⟩
    have hwC : w.1 < C := by
      by_contra! H
      exact (lt_irrefl _ (hC w.1 H w.2 hw))
    obtain ⟨u, hu, hum⟩ := Finset.exists_max_image S L ⟨w, (hS w).mpr ⟨hw, hwC⟩⟩
    have huval := hwval.trans_le (hum _ ((hS w).mpr ⟨hw, hwC⟩))
    refine ⟨w, hw, hwval, C, rfl,
      ⟨u, (hS u).mp hu, fun v hv ↦ hum v ((hS v).mpr hv), huval⟩, fun v ↦ ?_⟩
    constructor
    · rintro ⟨hv, hmax⟩
      have hvC : v.1 < C := by
        by_contra! H
        exact (hC v.1 H v.2 hv).not_ge (hmax hw)
      exact ⟨⟨hv, hvC⟩, fun q hq ↦ hmax hq.1⟩
    · rintro ⟨hv, hmax⟩
      exact ⟨hv.1, fun q hq ↦ by
        by_cases hqC : q.1 < C
        · exact hmax ⟨hq, hqC⟩
        · exact ((hC q.1 (le_of_not_gt hqC) q.2 hq).trans_le
            (hmax ⟨hw, hwC⟩)).le⟩
  · intro hn
    have hub (v : ℕ × ℕ) (hv : v ∈ D) : L v ≤ (F : ℝ) := by
      by_contra! H
      exact hn (hstrict.mpr ⟨v, hv, H⟩)
    obtain ⟨m, N, -, hc, -, hlim⟩ :=
      Base7bNHyper.held_stop_face_reachable hr x (fun i ↦ Nat.le_add_right r (y i)) hp
    change Tendsto (fun k ↦ L (N k, m k)) atTop (𝓝 (G (p : ℝ))) at hlim
    rw [hpF] at hlim
    have hleast (t : ℝ) (ht : t ∈ upperBounds (L '' D)) : (F : ℝ) ≤ t :=
      le_of_tendsto' hlim fun k ↦ ht ⟨(N k, m k), hc k, rfl⟩
    refine ⟨⟨by rintro _ ⟨v, hv, rfl⟩; exact hub v hv, fun t ht ↦ hleast t ht⟩, fun v hv ↦ ?_⟩
    constructor
    · intro hmax
      have heq : L v = (F : ℝ) :=
        (hub v hv).antisymm (hleast _ (by rintro _ ⟨q, hq, rfl⟩; exact hmax hq))
      refine ⟨?_, heq⟩
      by_contra! hN
      have hmax' : IsMaxOn (fun m ↦ L (v.1, m))
          {m | ∀ i, Discrete4NHyper.Compatible v.1 m r (x i)} v.2 :=
        fun q hq ↦ hmax (a := (v.1, q)) hq
      obtain ⟨e, he, hrel⟩ := hband v.1 hN v.2 hv hmax'
      exact (hsign v.1 hN v.2 hv e he hrel).2.1 heq
    · rintro ⟨-, heq⟩ q hq
      exact (hub q hq).trans_eq heq.symm

/-- A fixed-stop slice certificate. The residue table and the prefix
comparison use the same cutoff and polynomial witnesses. The height is
the greater of the fitted face and the best value in the retained prefix. -/
def SliceDecision {h : ℕ} (x : Fin h → ℕ) (r : ℕ) (y : Fin h → ℕ) (H : ℚ) (C : ℕ) : Prop :=
    let D := {v : ℕ × ℕ | ∀ i, Discrete4NHyper.Compatible v.1 v.2 r (x i)}
    let L := fun v : ℕ × ℕ ↦ Discrete4NHyper.totalLikelihood x v.1 v.2 r
    let p : ℚ := ((h * r : ℕ) : ℚ) / ((∑ i, x i : ℕ) : ℚ)
    let F : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) * p ^ r * (1 - p) ^ (x i - r)
    let a := h * r
    let b := ∑ i, y i
    let d := a + b
    let Z := max (NegHypergeometric.maxBlackDraws y) r + 2
    let E := Finset.Icc (-((d * (Z + 2) : ℕ) : ℤ)) ((d * (Z + 2) : ℕ) : ℤ)
    let F' : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) *
      ((a : ℚ) / d) ^ r * ((b : ℚ) / d) ^ y i
    F' = F ∧
    ∃ (B : ℕ) (P : ℤ → ℚ[X]),
      ((∀ N ≥ B, ∀ m, (N,m) ∈ D → IsMaxOn (fun u ↦ L (N,u)) {u | (N,u) ∈ D} m →
      ∃ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e) ∧
    ∀ N ≥ B, ∀ m, (N,m) ∈ D → ∀ e ∈ E, (d : ℤ) * m = (a : ℤ) * N + e →
      ((F : ℝ) < L (N,m) ↔ 0 < (P e).leadingCoeff) ∧
      L (N,m) ≠ (F : ℝ) ∧
      (L (N,m) < (F : ℝ) ↔ (P e).leadingCoeff < 0)) ∧
      let strict := (∃ N < B, ∃ m, (N,m) ∈ D ∧ (F : ℝ) < L (N,m)) ∨
        (∃ e ∈ E, (∃ j < d, (d : ℤ) ∣ (a : ℤ) * j + e) ∧ 0 < (P e).leadingCoeff)
      (strict ↔ ∃ v ∈ D, (F : ℝ) < L v) ∧
      (¬ strict → C = B) ∧
      (strict → ∃ w ∈ D, (F : ℝ) < L w ∧
        C = max (Finset.univ.sup x + 1)
          (⌊L w * ((∑ i, x i : ℕ) : ℝ) * ((Finset.univ.sup x : ℕ) : ℝ) / (L w - (F : ℝ))⌋₊ + 1)) ∧
      IsGreatest (insert (F : ℝ) (L '' {v ∈ D | v.1 < C})) (H : ℝ) ∧
      IsLUB (L '' D) (H : ℝ) ∧
      (∀ v ∈ D, IsMaxOn L D v ↔ v.1 < C ∧ L v = (H : ℝ)) ∧
      ((¬ ∃ v ∈ D, IsMaxOn L D v) ↔
        ¬ strict ∧ ∀ v ∈ D, v.1 < B → L v < (F : ℝ))

/-- Atlas nhyper / r / criterion and failure. The
strict residue test and the finite prefix decide the height and all
co-winners; zero and saturated stopping counts retain their full branches. -/
theorem held_stop {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) (r : ℕ)
    (hf : ∃ N m, ∀ i, Discrete4NHyper.Compatible N m r (x i)) :
    let D := {v : ℕ × ℕ | ∀ i, Discrete4NHyper.Compatible v.1 v.2 r (x i)}
    let L := fun v : ℕ × ℕ ↦ Discrete4NHyper.totalLikelihood x v.1 v.2 r
    let p : ℚ := ((h * r : ℕ) : ℚ) / ((∑ i, x i : ℕ) : ℚ)
    let F : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) * p ^ r * (1 - p) ^ (x i - r)
    ((r = 0 ∧ (∀ i, x i = 0) ∧ (∀ v ∈ D, L v = 1 ∧ IsMaxOn L D v) ∧
      IsLUB (L '' D) 1) ∨
    (0 < r ∧ (∀ i, x i = r) ∧ (r, r) ∈ D ∧
      (∀ v ∈ D, IsMaxOn L D v ↔ v.1 = v.2) ∧ IsLUB (L '' D) 1) ∨
    (0 < r ∧ (∃ i, r < x i) ∧ ∃ (H : ℚ) (C : ℕ),
      IsLUB (L '' D) (H : ℝ) ∧ (F : ℝ) ≤ (H : ℝ) ∧
      (∀ v ∈ D, IsMaxOn L D v ↔ v.1 < C ∧ L v = (H : ℝ)) ∧
      ((∃ v ∈ D, IsMaxOn L D v) ↔ ∃ v ∈ D, v.1 < C ∧ L v = (H : ℝ)) ∧
      ((¬ ∃ v ∈ D, v.1 < C ∧ L v = (H : ℝ)) →
        H = F ∧ ∀ v ∈ D, L v < (F : ℝ)))) ∧
    (∀ y : Fin h → ℕ, (∀ i, x i = r + y i) → (∃ i, 0 < y i) → 0 < r →
      ∃ (H : ℚ) (C : ℕ), SliceDecision x r y H C) := by
  intro D L p F
  refine ⟨held_stop_complete_search hh x r hf, ?_⟩
  intro y hx hy hr
  let a := h * r
  let b := ∑ i, y i
  let d := a + b
  let F' : ℚ := ∏ i, ((x i - 1).choose (r - 1) : ℚ) *
    ((a : ℚ) / d) ^ r * ((b : ℚ) / d) ^ y i
  have ex : (fun i ↦ r + y i) = x := (funext hx).symm
  have hd : d = ∑ i, x i := by
    have H : ∑ i, (r + y i) = ∑ i, x i := congrArg (fun z : Fin h → ℕ ↦ ∑ i, z i) ex
    simpa [d, a, b, Finset.sum_add_distrib, nsmul_eq_mul] using H
  have hd' : (d : ℚ) ≠ 0 := by
    have H : 0 < d := Nat.add_pos_left (Nat.mul_pos hh hr) b
    exact_mod_cast H.ne'
  have hq : ((b : ℚ) / d : ℚ) = 1 - (a : ℚ) / d := by
    field_simp [hd']
    simp [d]
  have hF : F' = F := by
    unfold F' F p
    rw [hq, hd]
    exact Finset.prod_congr rfl fun i _ ↦ by
      rw [hx i, Nat.add_sub_cancel_left]
  have J := positive_slice hh hr y hy
  dsimp only at J
  have hF₀ : (∏ i, ((r + y i - 1).choose (r - 1) : ℚ) *
      ((a : ℚ) / d) ^ r * ((b : ℚ) / d) ^ y i) = F := by
    rw [hF.symm]
    exact Finset.prod_congr rfl fun i _ ↦ by rw [hx i]
  rw [hF₀] at J
  simp only [← hx] at J
  obtain ⟨B, P, htable, hs, hwin, hface⟩ := J
  by_cases hstrict : ∃ v ∈ D, (F : ℝ) < L v
  · obtain ⟨w₀, hw₀, hw₀F, C, hC, ⟨w, hw, hwm, hwval⟩, hmax⟩ := hwin (hs.mpr hstrict)
    have hm := (hmax w).mpr ⟨hw, hwm⟩
    obtain ⟨H, hH⟩ := compatible_likelihood_rational hr x hm.1
    change (H : ℝ) = L w at hH
    refine ⟨H, C, hF, B, P, htable, hs, fun h ↦ (h (hs.mpr hstrict)).elim,
      fun _ ↦ ⟨w₀, hw₀, hw₀F, hC⟩, ?_, ?_, ?_, ?_⟩
    · rw [hH]
      refine ⟨Or.inr ⟨w, hw, rfl⟩, ?_⟩
      rintro _ (he | ⟨v, hv, rfl⟩)
      · exact (mem_singleton_iff.mp he).trans_le hwval.le
      · exact hwm hv
    · rw [hH]
      exact hm.2.isLUB hm.1
    · intro v hv
      constructor
      · intro hvmax
        exact ⟨((hmax v).mp ⟨hv, hvmax⟩).1.2,
          ((hm.2 hv).antisymm (hvmax hm.1)).trans hH.symm⟩
      · rintro ⟨-, he⟩ q hq
        exact (hm.2 hq).trans_eq (hH.symm.trans he.symm)
    · exact ⟨fun hn ↦ (hn ⟨w, hm.1, hm.2⟩).elim, fun h ↦ (h.1 (hs.mpr hstrict)).elim⟩
  · obtain ⟨hL, hmax⟩ := hface (mt hs.mp hstrict)
    refine ⟨F, B, hF, B, P, htable, hs, fun _ ↦ rfl,
      fun hf ↦ (hstrict (hs.mp hf)).elim, ?_, hL, hmax, ?_⟩
    · refine ⟨Or.inl rfl, ?_⟩
      rintro _ (he | ⟨v, hv, rfl⟩)
      · exact (mem_singleton_iff.mp he).le
      · exact hL.1 ⟨v, hv.1, rfl⟩
    · refine ⟨fun hn ↦ ⟨mt hs.mp hstrict, ?_⟩, ?_⟩
      · intro v hv hB
        refine (hL.1 ⟨v, hv, rfl⟩).lt_of_ne fun he ↦ ?_
        exact hn ⟨v, hv, (hmax v hv).mpr ⟨hB, he⟩⟩
      · rintro ⟨_, hl⟩ ⟨v, hv, hm⟩
        obtain ⟨hB, he⟩ := (hmax v hv).mp hm
        exact (hl v hv hB).ne he

/-- Atlas nhyper / all free / uniqueness. Compare the
exact rational fixed-stop heights, retaining all finite co-winners and
the deterministic stopping-count branches. -/
theorem all_free {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    let D := {v : ℕ × ℕ × ℕ | ∀ j, Discrete4NHyper.Compatible v.1 v.2.1 v.2.2 (x j)}
    let L := fun v : ℕ × ℕ × ℕ ↦ Discrete4NHyper.totalLikelihood x v.1 v.2.1 v.2.2
    let V := fun r : ℕ ↦ {z : ℝ | ∃ N m, (N, m, r) ∈ D ∧ z = L (N, m, r)}
    ((∃ i j, x i = 0 ∧ 0 < x j) → D = ∅) ∧
    (∀ c : ℕ, (∀ i, x i = c) →
      ((c, c, c) ∈ D ∧ IsMaxOn L D (c, c, c)) ∧
      ∀ v ∈ D, IsMaxOn L D v ↔ v.2.2 = c ∧ (c = 0 ∨ v.2.1 = v.1)) ∧
    (∀ i, (∀ j, x i ≤ x j) → 0 < x i → (∃ j, x i < x j) →
      let S := Finset.Icc 1 (x i)
      ∃ (H : ℕ → ℚ) (C : ℕ → ℕ) (r : ℕ), r ∈ S ∧ (∀ s ∈ S, H s ≤ H r) ∧
        (∀ s ∈ S, SliceDecision x s (fun j ↦ x j-s) (H s) (C s)) ∧
        (∀ s ∈ S, IsLUB (V s) (H s : ℝ)) ∧
        (∀ s ∈ S,
          let F : ℚ := ∏ j, ((x j - 1).choose (s - 1) : ℚ) *
            (((h * s : ℕ) : ℚ) / ((∑ j, x j : ℕ) : ℚ)) ^ s *
            (1 - ((h * s : ℕ) : ℚ) / ((∑ j, x j : ℕ) : ℚ)) ^ (x j - s)
          IsGreatest (insert (F : ℝ)
            {z : ℝ | ∃ N m, N < C s ∧ (N,m,s) ∈ D ∧ z = L (N,m,s)}) (H s : ℝ)) ∧
        (∀ v ∈ D, IsMaxOn L D v ↔ v.2.2 ∈ S ∧ v.1 < C v.2.2 ∧ L v = (H r : ℝ)) ∧
        ((∃ v ∈ D, IsMaxOn L D v) ↔
          ∃ s ∈ S, H s = H r ∧ ∃ N m, N < C s ∧ (N, m, s) ∈ D ∧ L (N, m, s) = (H r : ℝ))) := by
  classical
  intro D L V
  refine ⟨?_, ?_, ?_⟩
  · intro h
    apply Set.eq_empty_iff_forall_notMem.mpr
    intro v hv
    exact (Base7bNHyper.all_free_maximizing_escape hh x).1 h ⟨v.1, v.2.1, v.2.2, hv⟩
  · intro c hx
    have ex : x = fun _ ↦ c := funext hx
    subst x
    obtain ⟨he, hb⟩ := Discrete4NHyper.constant_attains_saturated (h := h) c
    have hc : (c, c, c) ∈ D := by
      intro i
      refine ⟨le_rfl, le_rfl, ?_⟩
      by_cases h : c = 0 <;> simp [h]
    refine ⟨⟨hc, ?_⟩, fun v hv ↦ ?_⟩
    · intro v _
      change L v ≤ L (c, c, c)
      rw [show L (c, c, c) = 1 from he]
      exact hb v.1 v.2.1 v.2.2
    constructor
    · intro hmax
      have hsat : L v = 1 := (hb v.1 v.2.1 v.2.2).antisymm (he ▸ hmax hc)
      exact (Discrete4NHyper.constant_saturated_iff hh v.1 v.2.1 v.2.2 c).mp hsat |>.2.2
    · intro H
      have hsat : L v = 1 := (Discrete4NHyper.constant_saturated_iff hh v.1 v.2.1 v.2.2 c).mpr
        ⟨(hv ⟨0, hh⟩).1, (hv ⟨0, hh⟩).2.1, H⟩
      intro q _
      change L q ≤ L v
      rw [hsat]
      exact hb q.1 q.2.1 q.2.2
  · intro i hi hpos hne S
    obtain ⟨j, hj⟩ := hne
    let F (s : ℕ) : ℚ := ∏ j, ((x j - 1).choose (s - 1) : ℚ) *
      (((h * s : ℕ) : ℚ) / ((∑ j, x j : ℕ) : ℚ)) ^ s *
      (1 - ((h * s : ℕ) : ℚ) / ((∑ j, x j : ℕ) : ℚ)) ^ (x j - s)
    let Prefix (s C : ℕ) := {z : ℝ | ∃ N m, N < C ∧ (N,m,s) ∈ D ∧ z = L (N,m,s)}
    have hA (s : ℕ) (hs : s ∈ S) :
        ∃ (H : ℚ) (C : ℕ), SliceDecision x s (fun j ↦ x j-s) H C ∧
          IsLUB (V s) (H : ℝ) ∧ IsGreatest (insert (F s : ℝ) (Prefix s C)) (H : ℝ) ∧
          ∀ N m, (N, m, s) ∈ D →
            (IsMaxOn (fun v : ℕ × ℕ ↦ L (v.1, v.2, s)) {v | (v.1, v.2, s) ∈ D} (N, m) ↔
              N < C ∧ L (N, m, s) = (H : ℝ)) := by
      have hs' : 1 ≤ s ∧ s ≤ x i := Finset.mem_Icc.mp hs
      have hr : 0 < s := hs'.1
      have hxs (k : Fin h) : s ≤ x k := hs'.2.trans (hi k)
      let T := Finset.univ.sup x
      have hf : ∃ N m, ∀ k, Discrete4NHyper.Compatible N m s (x k) := by
        refine ⟨T, s, fun k ↦ ?_⟩
        have hk : x k ≤ T := Finset.le_sup (Finset.mem_univ k)
        refine ⟨(hxs k).trans hk, le_rfl, ?_⟩
        rw [ite_eq_right hr.ne']
        exact ⟨hxs k, Nat.sub_le_sub_right hk s⟩
      obtain ⟨H, C, hdecision⟩ :=
        (held_stop hh x s hf).2 (fun j ↦ x j - s)
          (fun j ↦ (Nat.add_sub_of_le (hxs j)).symm)
          ⟨j, Nat.sub_pos_of_lt (hs'.2.trans_lt hj)⟩ hr
      obtain ⟨_, _, _, _, _, _, _, hprefix, hsup, hmax, _⟩ := id hdecision
      have hV : (fun v : ℕ × ℕ ↦ L (v.1, v.2, s)) ''
          {v : ℕ × ℕ | (v.1, v.2, s) ∈ D} = V s := by
        ext z
        constructor
        · rintro ⟨⟨N, m⟩, hv, rfl⟩
          exact ⟨N, m, hv, rfl⟩
        · rintro ⟨N, m, hv, rfl⟩
          exact ⟨(N, m), hv, rfl⟩
      have hP : (fun v : ℕ × ℕ ↦ L (v.1, v.2, s)) ''
          {v : ℕ × ℕ | (v.1, v.2, s) ∈ D ∧ v.1 < C} = Prefix s C := by
        ext z
        constructor
        · rintro ⟨⟨N, m⟩, ⟨hv, hN⟩, rfl⟩
          exact ⟨N, m, hN, hv, rfl⟩
        · rintro ⟨N, m, hN, hv, rfl⟩
          exact ⟨(N, m), ⟨hv, hN⟩, rfl⟩
      exact ⟨H, C, hdecision, hV ▸ hsup, hP ▸ hprefix, fun N m hm ↦ hmax (N, m) hm⟩
    have Hchoice (s : ℕ) : ∃ (H : ℚ) (C : ℕ), s ∈ S →
        SliceDecision x s (fun j ↦ x j-s) H C ∧
        IsLUB (V s) (H : ℝ) ∧ IsGreatest (insert (F s : ℝ) (Prefix s C)) (H : ℝ) ∧
        ∀ N m, (N, m, s) ∈ D →
          (IsMaxOn (fun v : ℕ × ℕ ↦ L (v.1, v.2, s)) {v | (v.1, v.2, s) ∈ D} (N, m) ↔
            N < C ∧ L (N, m, s) = (H : ℝ)) := by
      by_cases hs : s ∈ S
      · obtain ⟨H, C, h⟩ := hA s hs
        exact ⟨H, C, fun _ ↦ h⟩
      · exact ⟨0, 0, fun h ↦ (hs h).elim⟩
    choose H C hSlice using Hchoice
    have hS : S.Nonempty := ⟨1, Finset.mem_Icc.mpr ⟨le_rfl, hpos⟩⟩
    obtain ⟨r, hr, hmax⟩ := Finset.exists_max_image S H hS
    have hstop (v : ℕ × ℕ × ℕ) (hv : v ∈ D) : v.2.2 ∈ S := by
      have h := (hv i).2.2
      have hn : v.2.2 ≠ 0 := by
        intro he
        simp [he, hpos.ne'] at h
      rw [ite_eq_right hn] at h
      exact Finset.mem_Icc.mpr ⟨Nat.pos_of_ne_zero hn, h.1⟩
    have hglob (v : ℕ × ℕ × ℕ) (hv : v ∈ D) : L v ≤ (H r : ℝ) := by
      have hs := hstop v hv
      exact ((hSlice v.2.2 hs).2.1.1 ⟨v.1, v.2.1, hv, rfl⟩).trans
        (by exact_mod_cast hmax _ hs)
    have hwinners : ∀ v ∈ D, IsMaxOn L D v ↔
        v.2.2 ∈ S ∧ v.1 < C v.2.2 ∧ L v = (H r : ℝ) := by
      intro v hv
      have hs := hstop v hv
      constructor
      · intro hm
        have He : (H r : ℝ) ≤ L v := (hSlice r hr).2.1.2 (by
          rintro _ ⟨N, m, hw, rfl⟩
          exact hm hw)
        have Hs : IsMaxOn (fun w : ℕ × ℕ ↦ L (w.1, w.2, v.2.2))
            {w | (w.1, w.2, v.2.2) ∈ D} (v.1, v.2.1) :=
          fun q hq ↦ hm (a := (q.1, q.2, v.2.2)) hq
        exact ⟨hs, ((hSlice _ hs).2.2.2 _ _ hv).mp Hs |>.1, (hglob v hv).antisymm He⟩
      · rintro ⟨-, -, he⟩ q hq
        exact (hglob q hq).trans_eq he.symm
    refine ⟨H, C, r, hr, hmax, fun s hs ↦ (hSlice s hs).1,
      fun s hs ↦ (hSlice s hs).2.1, fun s hs ↦ (hSlice s hs).2.2.1, hwinners, ?_⟩
    constructor
    · rintro ⟨⟨N, m, s⟩, hv, hw⟩
      obtain ⟨hs, hN, hL⟩ := (hwinners (N, m, s) hv).mp hw
      have HB : L (N, m, s) ≤ (H s : ℝ) := (hSlice s hs).2.1.1 ⟨N, m, hv, rfl⟩
      have HQ : (H r : ℝ) ≤ (H s : ℝ) := hL ▸ HB
      exact ⟨s, hs, (hmax s hs).antisymm (by exact_mod_cast HQ), N, m, hN, hv, hL⟩
    · rintro ⟨s, hs, -, N, m, hN, hv, hL⟩
      exact ⟨(N, m, s), hv, (hwinners (N, m, s) hv).mpr ⟨hs, hN, hL⟩⟩

end UnivariateML.J4NHyper
end
