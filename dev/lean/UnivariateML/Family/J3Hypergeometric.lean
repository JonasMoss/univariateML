module

public import UnivariateML.Family.Hypergeometric
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.J3Hypergeometric

open Hypergeometric

variable {h : ℕ}

private theorem likelihood_positive {K N n : ℕ} {x : Fin h → ℕ}
    (hx : ∀ i, Compatible K N n (x i)) : 0 < likelihood K N n x := by
  unfold likelihood
  apply Finset.prod_pos
  intro i _
  rw [mass, ite_eq_left (hx i)]
  positivity

private theorem adjacent_order {u v r : ℝ} (hu : 0 < u) (hv : v = u * r) :
    (u ≤ v ↔ 1 ≤ r) ∧ (v ≤ u ↔ r ≤ 1) := by
  rw [hv]
  constructor
  · simpa only [mul_one] using (mul_le_mul_iff_right₀ hu : u * 1 ≤ u * r ↔ 1 ≤ r)
  · simpa only [mul_one] using (mul_le_mul_iff_right₀ hu : u * r ≤ u * 1 ↔ r ≤ 1)

private theorem adjacent_comparison {f : ℕ → ℝ} {a b : ℕ} (hab : a ≤ b)
    (hs : ∀ j, a ≤ j → j < b → f j ≤ f (j + 1)) : f a ≤ f b := by
  have h (j : ℕ) (haj : a ≤ j) : j ≤ b → f a ≤ f j := by
    induction j, haj using Nat.le_induction with
    | base => exact fun _ ↦ le_rfl
    | succ j hj ih =>
        intro h
        exact (ih (by omega)).trans (hs j hj (by omega))
  exact h b hab le_rfl

private theorem local_max_iff {D : Set ℕ} {f r : ℕ → ℝ} {k : ℕ} (hk : k ∈ D)
    (hD : ∀ ⦃a b j⦄, a ∈ D → b ∈ D → a ≤ j → j ≤ b → j ∈ D)
    (hop : ∀ j ∈ D, j + 1 ∈ D →
      (f j ≤ f (j + 1) ↔ 1 ≤ r j) ∧ (f (j + 1) ≤ f j ↔ r j ≤ 1))
    (hcross : ∀ i ∈ D, i + 1 ∈ D → ∀ j ∈ D, j + 1 ∈ D →
      i < j → r i ≤ 1 → r j < 1) :
    IsMaxOn f D k ↔ (k + 1 ∈ D → r k ≤ 1) ∧
      (∀ j ∈ D, j + 1 = k → 1 ≤ r j) := by
  constructor
  · intro hm
    refine ⟨fun hs ↦ (hop k hk hs).2.mp (hm hs), ?_⟩
    intro j hj he
    apply (hop j hj (by rwa [he])).1.mp
    rw [he]
    exact hm hj
  · rintro ⟨hout, hin⟩ j hj
    rcases le_total j k with h | h
    · apply adjacent_comparison h
      intro i hji hik
      have hi : i ∈ D := hD hj hk hji hik.le
      have hi' : i + 1 ∈ D := hD hj hk (by omega) (by omega)
      apply (hop i hi hi').1.mpr
      by_cases he : i + 1 = k
      · exact hin i hi he
      · have hp : k - 1 ∈ D := hD hj hk (by omega) (by omega)
        by_contra! hlt
        exact (hcross i hi hi' (k - 1) hp (by rwa [show k - 1 + 1 = k by omega])
          (by omega) hlt.le).not_ge (hin _ hp (by omega))
    · have hb : ∀ i, k ≤ i → i < j → f (i + 1) ≤ f i := by
        intro i hki hij
        have hs : k + 1 ∈ D := hD hk hj (by omega) (by omega)
        have hi : i ∈ D := hD hk hj hki hij.le
        have hi' : i + 1 ∈ D := hD hk hj (by omega) (by omega)
        apply (hop i hi hi').2.mpr
        rcases hki.eq_or_lt with rfl | hlt
        · exact hout hs
        · exact (hcross k hk hs i hi hi' hlt (hout hs)).le
      have he := adjacent_comparison (f := fun x ↦ -f x) h
        (fun i hi hj' ↦ neg_le_neg (hb i hi hj'))
      exact neg_le_neg_iff.mp he

private theorem composition_local {N n : ℕ} (x : Fin h → ℕ) (hh : 0 < h) (hn : 0 < n)
    {j : ℕ} (hj : j ∈ compositionDomain N n x) :
    IsMaxOn (fun k ↦ likelihood k N n x) (compositionDomain N n x) j ↔
      (j + 1 ∈ compositionDomain N n x → compositionRatio j N n x ≤ 1) ∧
      (∀ i ∈ compositionDomain N n x, i + 1 = j → 1 ≤ compositionRatio i N n x) := by
  have hN : n ≤ N := by
    obtain ⟨ha, _, hb⟩ := hj.2 ⟨0, hh⟩
    omega
  apply local_max_iff hj
  · intro a b t ha hb hat htb
    refine ⟨htb.trans hb.1, fun i ↦ ?_⟩
    obtain ⟨h1, h2, _⟩ := ha.2 i
    have h3 := (hb.2 i).2.2
    omega
  · intro i hi hi'
    exact adjacent_order (likelihood_positive fun k ↦
      ⟨hi.1, hN, (hi.2 k).1, (hi.2 k).2.1, (hi.2 k).2.2⟩)
        (composition_adjacent hN hi hi')
  · intro i hi hi' k hk hk' hik hr
    exact (composition_ratio_strict hh hn hik hi hi' hk hk').trans_le hr

/-- Atlas hyper, N+k, criterion and uniqueness: feasibility is exactly
attainment; compatible zero draws give the entire composition interval,
and positive draws give the bottom winner and its adjacent ratio-one tie. -/
theorem held_draws {N n : ℕ} (x : Fin h → ℕ) (hh : 0 < h) :
    let D := compositionDomain N n x
    let W := {j ∈ D | IsMaxOn (fun K ↦ likelihood K N n x) D j}
    (W.Nonempty ↔ D.Nonempty) ∧
    (n = 0 → W = if (∀ i, x i = 0) then Iic N else ∅) ∧
    (0 < n → D.Nonempty →
      ∃ k ∈ D, W = {j | j = k ∨
        (j = k + 1 ∧ k + 1 ∈ D ∧ compositionRatio k N n x = 1)}) ∧
    (0 < n → ∀ j ∈ D, j ∈ W ↔
      (j + 1 ∈ D → compositionRatio j N n x ≤ 1) ∧
      (∀ i ∈ D, i + 1 = j → 1 ≤ compositionRatio i N n x)) := by
  classical
  dsimp only
  have hpos (hn : 0 < n) (hne : (compositionDomain N n x).Nonempty) :=
    composition_maximizers x hh hn (by
      obtain ⟨j, hj⟩ := hne
      obtain ⟨ha, _, hb⟩ := hj.2 ⟨0, hh⟩
      omega) hne
  have hzero (hn : n = 0) :
      {j ∈ compositionDomain N n x |
        IsMaxOn (fun K ↦ likelihood K N n x) (compositionDomain N n x) j} =
        if (∀ i, x i = 0) then Iic N else ∅ := by
    subst n
    split_ifs with hz
    · ext j
      constructor
      · exact fun hj ↦ hj.1.1
      · intro hj
        have hd : j ∈ compositionDomain N 0 x :=
          ⟨hj, fun i ↦ by rw [hz i]; exact ⟨Nat.zero_le _, le_rfl, by simpa using hj⟩⟩
        refine ⟨hd, fun k hk ↦ ?_⟩
        change likelihood k N 0 x ≤ likelihood j N 0 x
        rw [composition_flat x hk.1 hz, composition_flat x hd.1 hz]
    · ext j
      constructor
      · intro hj
        exact (hz fun i ↦ Nat.eq_zero_of_le_zero (hj.1.2 i).2.1).elim
      · exact False.elim
  refine ⟨⟨fun ⟨j, hj⟩ ↦ ⟨j, hj.1⟩, ?_⟩, hzero, ?_, ?_⟩
  · intro hne
    rcases Nat.eq_zero_or_pos n with hn | hn
    · obtain ⟨j, hj⟩ := hne
      have hz (i : Fin h) : x i = 0 := Nat.eq_zero_of_le_zero (by simpa only [hn] using (hj.2 i).2.1)
      rw [hzero hn, ite_eq_left hz]
      exact ⟨0, Nat.zero_le N⟩
    · obtain ⟨k, _, hk⟩ := hpos hn hne
      exact ⟨k, (hk k).mpr (Or.inl rfl)⟩
  · intro hn hne
    obtain ⟨k, hk, hw⟩ := hpos hn hne
    exact ⟨k, hk, Set.ext hw⟩

  · intro hn j hj
    exact ⟨fun hw ↦ (composition_local x hh hn hj).mp hw.2,
      fun hr ↦ ⟨hj, (composition_local x hh hn hj).mpr hr⟩⟩

/-- Atlas hyper, N+m, criterion and uniqueness: the draw-count slice attains
exactly when feasible, including the full interval when the marked count is zero. -/
theorem held_marked {N K : ℕ} (x : Fin h → ℕ) (hh : 0 < h) :
    let D := compositionDomain N K x
    let W := {j ∈ D | IsMaxOn (fun n ↦ likelihood K N n x) D j}
    (W.Nonempty ↔ D.Nonempty) ∧
    (K = 0 → W = if (∀ i, x i = 0) then Iic N else ∅) ∧
    (0 < K → D.Nonempty →
      ∃ k ∈ D, W = {j | j = k ∨
        (j = k + 1 ∧ k + 1 ∈ D ∧ compositionRatio k N K x = 1)}) ∧
    (0 < K → ∀ j ∈ D, j ∈ W ↔
      (j + 1 ∈ D → compositionRatio j N K x ≤ 1) ∧
      (∀ i ∈ D, i + 1 = j → 1 ≤ compositionRatio i N K x)) := by
  classical
  have hs : (fun n ↦ likelihood K N n x) = fun n ↦ likelihood n N K x :=
    funext fun n ↦ likelihood_swap K N n x
  dsimp only
  rw [hs]
  exact held_draws x hh


private theorem population_up {K n N M : ℕ} {x : Fin h → ℕ}
    (hN : N ∈ populationDomain K n x) (hNM : N ≤ M) :
    M ∈ populationDomain K n x :=
  ⟨hN.1.trans hNM, hN.2.1.trans hNM,
    fun i ↦ ⟨(hN.2.2 i).1, (hN.2.2 i).2.1, by have := (hN.2.2 i).2.2; omega⟩⟩

private theorem population_order {K n N : ℕ} {x : Fin h → ℕ}
    (hc : N ∈ populationDomain K n x) :
    let f := fun M ↦ likelihood K M n x
    (f N ≤ f (N + 1) ↔ 1 ≤ populationRatio K N n x) ∧
    (f (N + 1) ≤ f N ↔ populationRatio K N n x ≤ 1) :=
  adjacent_order (likelihood_positive fun i ↦
    ⟨hc.1, hc.2.1, (hc.2.2 i).1, (hc.2.2 i).2.1, (hc.2.2 i).2.2⟩)
      (population_adjacent hc)

private theorem population_example :
    let x : Fin 1 → ℕ := ![1]
    let D := populationDomain 2 2 x
    {j ∈ D | IsMaxOn (fun N ↦ likelihood 2 N 2 x) D j} = {3, 4} := by
  let x : Fin 1 → ℕ := ![1]
  have hx (i : Fin 1) : x i = 1 := by fin_cases i; rfl
  have hD (N : ℕ) : N ∈ populationDomain 2 2 x ↔ 3 ≤ N := by
    change (2 ≤ N ∧ 2 ≤ N ∧ ∀ i, x i ≤ 2 ∧ x i ≤ 2 ∧ 2 + 2 ≤ N + x i) ↔ 3 ≤ N
    simp only [hx, Fin.forall_fin_one]
    omega
  have hR : populationRatio 2 3 2 x = 1 := by
    norm_num [populationRatio, Fin.prod_univ_succ, hx]
  obtain ⟨k, hk, hw⟩ := population_maximizers (K := 2) (n := 2) x (by decide) (by decide) (by decide)
    (fun i ↦ by rw [hx]; decide) ⟨0, by rw [hx]; decide⟩
  have hkw := (hw k).mpr (Or.inl rfl)
  have hkge := (hD k).mp hk
  have he : k = 3 := by
    by_contra hk'
    by_cases h4 : k = 4
    · subst k
      have ht := (population_order ((hD 3).mpr le_rfl)).2.mpr hR.le
      have hw3 : IsMaxOn (fun N ↦ likelihood 2 N 2 x) (populationDomain 2 2 x) 3 :=
        fun _ hj ↦ (hkw.2 hj).trans ht
      rcases (hw 3).mp ⟨(hD 3).mpr le_rfl, hw3⟩ with h | h <;> omega
    · have hkD : k - 1 ∈ populationDomain 2 2 x := (hD _).mpr (by omega)
      have hin := (population_order hkD).1.mp (show likelihood 2 (k - 1) 2 x ≤
        likelihood 2 (k - 1 + 1) 2 x from by
          rw [show k - 1 + 1 = k by omega]
          exact hkw.2 hkD)
      have hout := population_single_crossing (h := 1) (x := x) (J := k - 1)
        (by decide) (by decide) (by decide) ((hD 3).mpr le_rfl) (by omega) hR.le
      exact hout.not_ge hin
  subst k
  ext j
  simpa [hR, mem_insert_iff, mem_singleton_iff] using hw j

/-- Atlas hyper, k+m, criterion and uniqueness: the complete unrestricted
population classification, with the cap singleton on the positive-count zero-data branch. -/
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
     {j ∈ E | IsMaxOn (fun N ↦ likelihood 2 N 2 y) E j} = {3, 4}) := by
  dsimp only
  refine ⟨?_, ?_, ?_, ?_, ?_, population_example⟩
  · constructor
    · rintro ⟨j, hj, hw⟩
      refine ⟨fun i ↦ ⟨(hj.2.2 i).1, (hj.2.2 i).2.1⟩, ?_⟩
      by_contra! he
      have hz i : x i = 0 := Nat.eq_zero_of_le_zero (he.2.2 i)
      exact (population_zero_escape x hh (Nat.pos_of_ne_zero he.1)
        (Nat.pos_of_ne_zero he.2.1) hz).2.2.2 ⟨j, hj, hw⟩
    · rintro ⟨hs, h⟩
      by_contra hw
      obtain ⟨hk, hn, hz⟩ := (population_nonattainment_iff x hh hs).mp
        (fun ⟨j, hj, hm⟩ ↦ hw ⟨j, hj, hm⟩)
      rcases h with e | e | ⟨i, hi⟩
      · exact hk.ne' e
      · exact hn.ne' e
      · exact hi.ne' (hz i)
  · intro hz
    have flat {j i : ℕ} (hj : j ∈ populationDomain K n x)
        (hi : i ∈ populationDomain K n x) : likelihood K i n x ≤ likelihood K j n x := by
      rw [population_flat hi hz, population_flat hj hz]
    refine ⟨Set.ext fun j ↦ ⟨fun hj ↦ hj.1, fun hj ↦ ⟨hj, fun _ hi ↦ flat hj hi⟩⟩, ?_⟩
    intro B
    exact Set.ext fun j ↦ ⟨fun hj ↦ hj.1, fun hj ↦ ⟨hj, fun _ hi ↦ flat hj.1 hi.1⟩⟩
  · intro hk hn hz
    refine ⟨?_, fun B hB ↦ Set.ext (capped_zero_population_maximizer x hh hk hn hz hB)⟩
    ext j
    refine ⟨fun hj ↦ ?_, False.elim⟩
    exact (population_zero_escape x hh hk hn hz).2.2.2 ⟨j, hj.1, hj.2⟩
  · intro hk hn hs hx
    obtain ⟨k, hkD, hw⟩ := population_maximizers x hh hk hn hs hx
    refine ⟨⟨k, hkD, Set.ext hw⟩, fun j ↦ ⟨?_, ?_⟩⟩
    · intro hj
      exact ⟨hj.1, (population_order hj.1).2.mp (hj.2 (population_up hj.1 (by omega))),
        fun i hi he ↦ (population_order hi).1.mp (by rw [he]; exact hj.2 hi)⟩
    · rintro ⟨hj, ho, hi⟩
      refine ⟨hj, (local_max_iff hj ?_ ?_ ?_).mpr ⟨fun _ ↦ ho, hi⟩⟩
      · intro a b t ha hb hat htb
        exact population_up ha hat
      · exact fun _ h _ ↦ population_order h
      · exact fun _ hd _ _ _ _ hl hr ↦ population_single_crossing hh hk hn hd hl hr

  · intro hk hn B j hj
    have hcap : j + 1 ∈ populationDomain K n x ∩ Iic B ↔ j < B :=
      ⟨fun h ↦ h.2, fun h ↦ ⟨population_up hj.1 (by omega), h⟩⟩
    have hlocal := local_max_iff (f := fun t ↦ likelihood K t n x)
      (r := fun t ↦ populationRatio K t n x) hj
      (by intro a b t ha hb hat htb; exact ⟨population_up ha.1 hat, htb.trans hb.2⟩)
      (fun _ ht _ ↦ population_order ht.1)
      (fun _ ht _ _ _ _ hi hr ↦ population_single_crossing hh hk hn ht.1 hi hr)
    rw [hlocal, hcap]
    refine and_congr_right fun _ ↦ ⟨?_, fun h i hi he ↦ h i hi.1 he⟩
    intro h i hi he
    exact h i ⟨hi, by exact (Nat.le_of_lt (show i < j by omega)).trans hj.2⟩ he

private theorem fixed_slice {N : ℕ} (x : Fin h → ℕ) (hh : 0 < h) (p : ℕ × ℕ) :
    let D := {q : ℕ × ℕ | q.2 ≤ N ∧ q.1 ∈ compositionDomain N q.2 x}
    let L := fun q : ℕ × ℕ ↦ likelihood q.1 N q.2 x
    let S := {q ∈ D | IsMaxOn (fun k ↦ likelihood k N q.2 x)
      (compositionDomain N q.2 x) q.1}
    (p ∈ D ∧ IsMaxOn L D p) ↔ p ∈ S ∧ IsMaxOn L S p := by
  dsimp only
  constructor
  · rintro ⟨hp, hmax⟩
    exact ⟨⟨hp, fun k hk ↦ hmax (show (k,p.2) ∈ _ from ⟨hp.1,hk⟩)⟩,
      fun q hq ↦ hmax hq.1⟩
  · rintro ⟨hp, hmax⟩
    refine ⟨hp.1, fun q hq ↦ ?_⟩
    obtain ⟨k, hk, hwin⟩ := (held_draws (N := N) (n := q.2) x hh).1.mpr ⟨q.1,hq.2⟩
    exact (hwin hq.2).trans (hmax (show (k,q.2) ∈ _ from ⟨⟨hq.1,hk⟩,hwin⟩))

private def fixedWinners (N : ℕ) (x : Fin h → ℕ) : Set (ℕ × ℕ) :=
  let D := {q : ℕ × ℕ | q.2 ≤ N ∧ q.1 ∈ compositionDomain N q.2 x}
  {p ∈ D | IsMaxOn (fun q : ℕ × ℕ ↦ likelihood q.1 N q.2 x) D p}

private theorem fixed_small {N : ℕ} {x : Fin h → ℕ} {S : Set (ℕ × ℕ)}
    (M : ℝ) (hp : S.Nonempty) (hb : ∀ p ∈ S, p.1 ≤ N ∧ p.2 ≤ N)
    (hgrid : ∀ j ≤ N, ∀ k ≤ N,
      ((j,k) ∈ S → j ∈ compositionDomain N k x ∧ likelihood j N k x = M) ∧
      ((j,k) ∉ S → j ∈ compositionDomain N k x → likelihood j N k x < M)) :
    fixedWinners N x = S := by
  classical
  ext p
  rcases p with ⟨j, k⟩
  change ((k ≤ N ∧ j ∈ compositionDomain N k x) ∧
    IsMaxOn (fun q : ℕ × ℕ ↦ likelihood q.1 N q.2 x)
      {q : ℕ × ℕ | q.2 ≤ N ∧ q.1 ∈ compositionDomain N q.2 x} (j,k)) ↔ (j,k) ∈ S
  constructor
  · rintro ⟨⟨hk,hj⟩,hw⟩
    by_contra he
    obtain ⟨⟨a,b⟩,hab⟩ := hp
    obtain ⟨ha,hb'⟩ := hb (a,b) hab
    obtain ⟨hD,hM⟩ := (hgrid a ha b hb').1 hab
    have hm := hw (show (a,b) ∈ _ from ⟨hb',hD⟩)
    change likelihood a N b x ≤ likelihood j N k x at hm
    rw [hM] at hm
    exact ((hgrid j hj.1 k hk).2 he hj).not_ge hm
  · intro hs
    obtain ⟨hj,hk⟩ := hb (j,k) hs
    obtain ⟨hD,hM⟩ := (hgrid j hj k hk).1 hs
    refine ⟨⟨hk,hD⟩, fun q hq ↦ ?_⟩
    change likelihood q.1 N q.2 x ≤ likelihood j N k x
    rw [hM]
    by_cases he : q ∈ S
    · exact ((hgrid q.1 hq.2.1 q.2 hq.1).1 he).2.le
    · exact ((hgrid q.1 hq.2.1 q.2 hq.1).2 he hq.2).le

private theorem three_winners : fixedWinners 3 (![0, 1] : Fin 2 → ℕ) =
    ({(1, 1), (1, 2), (2, 1)} : Set (ℕ × ℕ)) := by
  apply fixed_small (2 / 9)
  · exact ⟨(1,1), by simp⟩
  · intro p hp
    simp only [mem_insert_iff, mem_singleton_iff] at hp
    rcases hp with rfl | rfl | rfl <;> decide
  · intro j hj k hk
    interval_cases j <;> interval_cases k <;>
      norm_num [compositionDomain, likelihood, mass, Compatible, Fin.forall_fin_succ,
        Fin.prod_univ_succ, Nat.factorial, mem_insert_iff, mem_singleton_iff]

set_option maxHeartbeats 2000000 in
-- Exact rational comparisons on all 36 grid points.
private theorem five_winners : fixedWinners 5 (![0, 1, 1, 1, 1] : Fin 5 → ℕ) =
    ({(1, 4), (4, 1)} : Set (ℕ × ℕ)) := by
  apply fixed_small (256 / 3125)
  · exact ⟨(1,4), by simp⟩
  · intro p hp
    simp only [mem_insert_iff, mem_singleton_iff] at hp
    rcases hp with rfl | rfl <;> decide
  · intro j hj k hk
    interval_cases j <;> interval_cases k <;>
      norm_num [compositionDomain, likelihood, mass, Compatible, Fin.forall_fin_succ,
        Fin.prod_univ_succ, Nat.factorial, mem_insert_iff, mem_singleton_iff]

/-- Atlas hyper, N, uniqueness: compare the highest slice values after the
composition crossing, and retain every tied maximizer, including the two named grids. -/
theorem held_population (N : ℕ) (x : Fin h → ℕ) (hh : 0 < h) :
    let D := {q : ℕ × ℕ | q.2 ≤ N ∧ q.1 ∈ compositionDomain N q.2 x}
    let L := fun q : ℕ × ℕ ↦ likelihood q.1 N q.2 x
    let S := {q ∈ D | IsMaxOn (fun k ↦ likelihood k N q.2 x)
      (compositionDomain N q.2 x) q.1}
    let W := fun (B : ℕ) {m : ℕ} (y : Fin m → ℕ) ↦
      let E := {q : ℕ × ℕ | q.2 ≤ B ∧ q.1 ∈ compositionDomain B q.2 y}
      {p ∈ E | IsMaxOn (fun q : ℕ × ℕ ↦ likelihood q.1 B q.2 y) E p}
    {p ∈ D | IsMaxOn L D p} = {p ∈ S | IsMaxOn L S p} ∧
    (∀ p ∈ D, p ∈ S ↔ p.2 = 0 ∨
      ((p.1 + 1 ∈ compositionDomain N p.2 x → compositionRatio p.1 N p.2 x ≤ 1) ∧
        (∀ i ∈ compositionDomain N p.2 x, i + 1 = p.1 →
          1 ≤ compositionRatio i N p.2 x))) ∧
    W 3 (![0, 1] : Fin 2 → ℕ) = {(1, 1), (1, 2), (2, 1)} ∧
    W 5 (![0, 1, 1, 1, 1] : Fin 5 → ℕ) = {(1, 4), (4, 1)} :=
  ⟨Set.ext (fixed_slice x hh), by
    intro p hp
    rcases Nat.eq_zero_or_pos p.2 with hz | hz
    · have hx : ∀ i, x i = 0 := fun i ↦ Nat.eq_zero_of_le_zero (by simpa only [hz] using (hp.2.2 i).2.1)
      refine ⟨fun _ ↦ Or.inl hz, fun _ ↦ ⟨hp, fun j hj ↦ ?_⟩⟩
      change likelihood j N p.2 x ≤ likelihood p.1 N p.2 x
      rw [hz, composition_flat x hj.1 hx, composition_flat x hp.2.1 hx]
    · rw [or_iff_right hz.ne']
      exact ⟨fun h ↦ (composition_local x hh hz hp.2).mp h.2,
        fun h ↦ ⟨hp, (composition_local x hh hz hp.2).mpr h⟩⟩,
    three_winners, five_winners⟩

end UnivariateML.J3Hypergeometric

end
