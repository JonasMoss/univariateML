module

public import Asymptotics.Intrinsic.Entropy

set_option linter.style.header false

/-!
# Packing by threshold tests

## Deviations

The underlying class may have arbitrary indices. Tests use strict subgraphs
on individual coordinates. All packing arguments are finite.
-/

@[expose] public section
open MeasureTheory Finset Real
namespace Asymptotics.Intrinsic

variable {ι : Type*} {n : ℕ}

theorem threshold_cut (s : Finset ι) (a b : ι → ℝ) {R u : ℝ} (hr : 0 ≤ R)
    (ha : ∀ i ∈ s, |a i| ≤ R) (hb : ∀ i ∈ s, |b i| ≤ R)
    (h : 2 * R * u < ∑ i ∈ s, |a i - b i|) :
    ∃ t : ℝ, u < ((s.filter fun i ↦ ¬ (t < a i ↔ t < b i)).card : ℝ) := by
  let I (i : ι) := Set.Ico (min (a i) (b i)) (max (a i) (b i))
  let f (i : ι) := (I i).indicator (fun _ ↦ (1 : ℝ))
  have hi (i : ι) : Integrable (f i) := by
    exact (integrableOn_const (measure_Ico_lt_top.ne)).integrable_indicator measurableSet_Ico
  have he (i : ι) : (∫ t, f i t) = |a i - b i| := by
    unfold f I
    rw [integral_indicator_const _ measurableSet_Ico, smul_eq_mul, mul_one, Real.volume_real_Ico]
    rcases le_total (a i) (b i) with h'|h'
    · rw [max_eq_right h', min_eq_left h', abs_of_nonpos (sub_nonpos.mpr h')]
      simp [sub_nonneg.mpr h', neg_sub]
    · rw [max_eq_left h', min_eq_right h', abs_of_nonneg (sub_nonneg.mpr h')]
      simp [sub_nonneg.mpr h']
  by_contra ht
  have hle : ∀ t, ∑ i ∈ s, f i t ≤ (Set.Ico (-R) R).indicator (fun _ ↦ u) t := by
    intro t
    have hiff (i : ι) : t ∈ I i ↔ ¬ (t < a i ↔ t < b i) := by
      simp only [I, Set.mem_Ico, min_le_iff, lt_max_iff]
      grind
    by_cases hm : t ∈ Set.Ico (-R) R
    · rw [Set.indicator_of_mem hm]
      simp only [f, Set.indicator, hiff, sum_boole]
      exact le_of_not_gt fun hgt ↦ ht ⟨t, hgt⟩
    rw [Set.indicator_of_notMem hm]
    apply sum_nonpos
    intro i hi'
    have hai := abs_le.mp (ha i hi')
    have hbi := abs_le.mp (hb i hi')
    have hx : t ∉ I i := by simp only [Set.mem_Ico, I, min_le_iff, lt_max_iff] at *; grind
    exact (Set.indicator_of_notMem hx _).le
  have hi' : Integrable ((Set.Ico (-R) R).indicator (fun _ ↦ u)) :=
    (integrableOn_const measure_Ico_lt_top.ne).integrable_indicator measurableSet_Ico
  have hh := integral_mono (integrable_finsetSum s (fun i _ ↦ hi i)) hi' hle
  rw [integral_finsetSum _ fun i _ ↦ hi i, integral_indicator_const _ measurableSet_Ico,
    Real.volume_real_Ico, smul_eq_mul, max_eq_left (by linarith)] at hh
  simp_rw [he] at hh
  nlinarith

local notation "W" => EuclideanSpace ℝ (Fin n)

def passes (v : W) (z : Fin n × ℝ) : Prop := z.2 < v z.1

open scoped Classical in
theorem split_pairs {v : ι → W} {G : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ G i) (hv : ∀ t i, |v t i| ≤ G i)
    (D : Finset (ι × ι)) (hne : D.Nonempty) {δ : ℝ}
    (hd : ∀ p ∈ D, 4 * δ * (∑ i, G i ^ 2) < ‖v p.1 - v p.2‖ ^ 2) :
    ∃ z : Fin n × ℝ, ((D.filter fun p ↦ passes (v p.1) z ↔ passes (v p.2) z).card : ℝ)
      ≤ D.card * exp (-δ) := by
  have hx : ∃ i, 2 * G i * ((D.card : ℝ) * δ) <
      ∑ p ∈ D, |v p.1 i - v p.2 i| := by
    by_contra! he
    have hlt := sum_lt_sum_of_nonempty hne hd
    simp only [EuclideanSpace.norm_sq_eq, PiLp.sub_apply, Real.norm_eq_abs, sq_abs,
      sum_const, nsmul_eq_mul] at hlt
    rw [sum_comm] at hlt
    refine (not_le.mpr hlt) ?_
    rw [mul_sum, mul_sum]
    apply sum_le_sum
    intro i _
    calc
      _ ≤ ∑ p ∈ D, 2 * G i * |v p.1 i - v p.2 i| := by
        apply sum_le_sum
        intro p _
        have h := (abs_sub _ _).trans (add_le_add (hv p.1 i) (hv p.2 i))
        rw [← sq_abs, sq]
        exact mul_le_mul_of_nonneg_right (by linarith) (abs_nonneg _)
      _ ≤ _ := by
        rw [← mul_sum]
        exact (mul_le_mul_of_nonneg_left (he i)
          (mul_nonneg (by norm_num) (hg i))).trans (le_of_eq (by ring))
  obtain ⟨i, hi⟩ := hx
  obtain ⟨t, ht⟩ := threshold_cut D (fun p ↦ v p.1 i) (fun p ↦ v p.2 i)
    (hg i) (fun p _ ↦ hv p.1 i) (fun p _ ↦ hv p.2 i) hi
  refine ⟨(i,t), ?_⟩
  have hc := congrArg Nat.cast (card_filter_add_card_filter_not
    (s := D) (fun p ↦ v p.1 i > t ↔ v p.2 i > t) ) (α := ℕ) (β := ℝ)
  rw [Nat.cast_add] at hc
  unfold passes
  dsimp only
  have ht' := mul_le_mul_of_nonneg_left (add_one_le_exp (-δ))
    (Nat.cast_nonneg (α := ℝ) D.card)
  linarith


open scoped Classical in
noncomputable def pattern (v : W) (s : Finset (Fin n × ℝ)) := s.filter (passes v)

open scoped Classical in
theorem distinguish {v : ι → W} {G : Fin n → ℝ}
    (hg : ∀ i, 0 ≤ G i) (hv : ∀ t i, |v t i| ≤ G i)
    {δ : ℝ} (m : ℕ) (D : Finset (ι × ι))
    (hd : ∀ p ∈ D, 4 * δ * (∑ i, G i ^ 2) < ‖v p.1 - v p.2‖ ^ 2) :
    ∃ s : Finset (Fin n × ℝ), s.card ≤ m ∧
      ((D.filter fun p ↦ pattern (v p.1) s = pattern (v p.2) s).card : ℝ)
        ≤ D.card * exp (-(m : ℝ) * δ) := by
  induction m generalizing D with
  | zero => exact ⟨∅, by simp, by simp [pattern]⟩
  | succ m ih =>
    rcases D.eq_empty_or_nonempty with rfl|hne
    · exact ⟨∅, by simp, by simp⟩
    obtain ⟨z, hz⟩ := split_pairs hg hv D hne hd
    let E := D.filter fun p ↦ passes (v p.1) z ↔ passes (v p.2) z
    obtain ⟨s, hs, he⟩ := ih E fun p hp ↦ hd p (mem_filter.mp hp).1
    refine ⟨insert z s, (card_insert_le _ _).trans (Nat.succ_le_succ hs), ?_⟩
    have hsub : (D.filter fun p ↦ pattern (v p.1) (insert z s) =
        pattern (v p.2) (insert z s)) ⊆
        E.filter fun p ↦ pattern (v p.1) s = pattern (v p.2) s := by
      intro p hp
      obtain ⟨hmem, hpat⟩ := mem_filter.mp hp
      have hall (y) (hy : y ∈ insert z s) : passes (v p.1) y ↔ passes (v p.2) y := by
        have eq := Finset.ext_iff.mp hpat y
        simpa only [pattern, mem_filter, hy, true_and] using eq
      refine mem_filter.mpr ⟨mem_filter.mpr ⟨hmem, hall z (mem_insert_self ..)⟩, ?_⟩
      exact filter_congr fun y hy ↦ hall y (mem_insert_of_mem hy)
    refine (Nat.cast_le.mpr (card_le_card hsub)).trans (he.trans ?_)
    refine (mul_le_mul_of_nonneg_right hz (exp_pos _).le).trans ?_
    rw [mul_assoc, ← exp_add, Nat.cast_succ]
    exact le_of_eq (by ring_nf)

open scoped Classical in
def Growth (v : ι → W) (d : ℝ) : Prop :=
  ∀ (A : Finset ι) (s : Finset (Fin n × ℝ)) (y : ℝ), 1 ≤ y → (s.card : ℝ) ≤ exp y →
    ((A.image fun t ↦ pattern (v t) s).card : ℝ) ≤ exp (d * y)

theorem test_budget {d L : ℝ} (hd : 1 ≤ d) (hl : 0 ≤ L) (k : ℕ) :
    ∃ m : ℕ, 2 * L < (m : ℝ) * (1 / (4 * 16 ^ k)) ∧
      (m : ℝ) ≤ exp (L / (2 * d) + (16 * d + 16) * (k + 1 : ℝ)) := by
  have hd' : 0 < d := by linarith
  let x := (2 * L + 1) * (4 * 16 ^ k)
  refine ⟨⌈x⌉₊, ?_, ?_⟩
  · rw [← mul_div_assoc, mul_one, lt_div_iff₀ (by positivity)]
    exact lt_of_lt_of_le (by unfold x; nlinarith [show (0 : ℝ) < 16 ^ k by positivity])
      (Nat.le_ceil x)
  have h1 : x + 1 ≤ (8 * L + 5) * 16 ^ k := by
    unfold x
    nlinarith [show (1 : ℝ) ≤ 16 ^ k from one_le_pow₀ (by norm_num)]
  have h2 : 8 * L + 5 ≤ exp (L / (2 * d) + 16 * d) := by
    rw [exp_add]
    have h := mul_le_mul (add_one_le_exp (L / (2 * d)))
      (show 16 * d ≤ exp (16 * d) by linarith [add_one_le_exp (16 * d)])
      (by positivity) (exp_pos _).le
    refine le_trans ?_ h
    field_simp
    nlinarith
  have h3 : (16 : ℝ) ^ k ≤ exp (k * (16 : ℝ)) := by
    rw [exp_nat_mul]
    exact pow_le_pow_left₀ (by norm_num) (by linarith [add_one_le_exp (16 : ℝ)]) _
  refine (Nat.ceil_lt_add_one (by unfold x; positivity : 0 ≤ x)).le.trans (h1.trans ?_)
  refine (mul_le_mul h2 h3 (by positivity) (exp_pos _).le).trans ?_
  rw [← exp_add, exp_le_exp]
  nlinarith [mul_nonneg hd'.le (Nat.cast_nonneg (α := ℝ) k)]

open scoped Classical in
theorem Growth.packing {v : ι → W} {G : Fin n → ℝ} {d : ℝ}
    (h : Growth v d) (hd : 1 ≤ d)
    (hg : ∀ i, 0 ≤ G i) (hv : ∀ t i, |v t i| ≤ G i)
    (k : ℕ) (A : Finset ι)
    (hsep : ∀ t ∈ A, ∀ u ∈ A, t ≠ u →
      4 * (1 / (4 * 16 ^ k)) * (∑ i, G i ^ 2) < ‖v t - v u‖ ^ 2) :
    (A.card : ℝ) ≤ exp ((2 * d * (16 * d + 16)) * (k + 1 : ℝ)) := by
  rcases A.eq_empty_or_nonempty with rfl|hne
  · simp only [card_empty, Nat.cast_zero]; positivity
  have hp : 0 < (A.card : ℝ) := by exact_mod_cast card_pos.mpr hne
  let L := log (A.card : ℝ)
  have hL : 0 ≤ L := log_nonneg (by exact_mod_cast card_pos.mpr hne)
  have hd' : 0 < d := by linarith
  obtain ⟨m, hm, hm'⟩ := test_budget hd hL k
  let D := (A ×ˢ A).filter fun p ↦ p.1 ≠ p.2
  have hD (p) (hp : p ∈ D) := hsep p.1 (mem_product.mp (mem_filter.mp hp).1).1
    p.2 (mem_product.mp (mem_filter.mp hp).1).2 (mem_filter.mp hp).2
  obtain ⟨s, hs, he⟩ := distinguish hg hv m D hD
  have ht : (D.card : ℝ) * exp (-(m : ℝ) * (1 / (4 * 16 ^ k))) < 1 := by
    have hcard : (D.card : ℝ) ≤ exp L * exp L := by
      rw [show exp L = A.card from exp_log hp]
      exact_mod_cast (card_filter_le _ _).trans (card_product A A).le
    refine lt_of_le_of_lt (mul_le_mul_of_nonneg_right hcard (exp_pos _).le) ?_
    rw [← exp_add, ← exp_add, exp_lt_one_iff]
    linarith
  have hinj : Set.InjOn (fun t ↦ pattern (v t) s) (A : Set ι) := by
    intro t ht' u hu heq
    by_contra hn
    have hh := he.trans_lt ht
    have hmem : (t,u) ∈ D.filter (fun p ↦ pattern (v p.1) s = pattern (v p.2) s) :=
      mem_filter.mpr ⟨mem_filter.mpr ⟨mem_product.mpr ⟨ht',hu⟩, hn⟩, heq⟩
    exact (not_le.mpr hh) (by exact_mod_cast card_pos.mpr ⟨_, hmem⟩)
  have hh := h A s _ (by
    have : 0 ≤ L / (2*d) := by positivity
    nlinarith [mul_nonneg hd'.le (Nat.cast_nonneg (α := ℝ) k), Nat.cast_nonneg (α := ℝ) k])
    ((Nat.cast_le.mpr hs).trans hm')
  rw [card_image_of_injOn hinj, ← Real.log_le_iff_le_exp hp] at hh
  rw [← Real.log_le_iff_le_exp hp]
  have heq : d * (L / (2 * d)) = L / 2 := by field_simp
  unfold L at *
  linarith

open scoped Classical in
theorem Growth.cover {v : ι → W} {G : Fin n → ℝ} {d J : ℝ}
    (h : Growth v d) (hd : 1 ≤ d)
    (hg : ∀ i, 0 ≤ G i) (hv : ∀ t i, |v t i| ≤ G i)
    (hJ : Real.sqrt (∑ i, G i ^ 2) ≤ J) :
    PolynomialCover v J (2 * d * (16 * d + 16)) := by
  intro k
  let R := J / 4 ^ k
  let N := exp (2 * d * (16 * d + 16) * (k + 1 : ℝ))
  have hr : 0 ≤ R := div_nonneg ((sqrt_nonneg _).trans hJ) (by positivity)
  have hpack (A : Finset ι) (ha : ∀ t ∈ A, ∀ u ∈ A, t ≠ u → R < ‖v t - v u‖) :
      (A.card : ℝ) ≤ N := by
    apply h.packing hd hg hv
    intro t ht u hu hn
    refine lt_of_le_of_lt ?_ (pow_lt_pow_left₀ (ha t ht u hu hn) hr (by decide : 2 ≠ 0))
    have hsq := pow_le_pow_left₀ (sqrt_nonneg _) hJ 2
    rw [sq_sqrt (sum_nonneg fun _ _ ↦ sq_nonneg _)] at hsq
    unfold R
    rw [div_pow, ← pow_mul, mul_comm k, pow_mul]
    norm_num
    field_simp
    linarith
  by_contra hnone
  have build (m : ℕ) : ∃ A : Finset ι, A.card = m ∧
      ∀ t ∈ A, ∀ u ∈ A, t ≠ u → R < ‖v t - v u‖ := by
    induction m with
    | zero => exact ⟨∅, by simp⟩
    | succ m ih =>
      obtain ⟨A, hA, ha⟩ := ih
      have hnew : ∃ t, ∀ u ∈ A, R < ‖v t - v u‖ := by
        by_contra! hno
        apply hnone
        refine ⟨A.image v, (Nat.cast_le.mpr card_image_le).trans (hpack A ha), fun t ↦ ?_⟩
        obtain ⟨u, hu, hh⟩ := hno t
        exact ⟨v u, mem_image_of_mem v hu, hh⟩
      obtain ⟨w, hw⟩ := hnew
      have hn : w ∉ A := fun hmem ↦ (not_le.mpr (hw w hmem)) (by simpa using hr)
      refine ⟨insert w A, by rw [card_insert_of_notMem hn, hA], ?_⟩
      intro t ht u hu hne
      rcases mem_insert.mp ht with rfl|htA <;> rcases mem_insert.mp hu with rfl|hu
      · exact (hne rfl).elim
      · exact hw _ hu
      · rw [norm_sub_rev]; exact hw _ htA
      · exact ha t htA u hu hne
  obtain ⟨m, hm⟩ := exists_nat_gt N
  obtain ⟨A, hA, ha⟩ := build m
  exact (not_le.mpr hm) (hA ▸ hpack A ha)

end Asymptotics.Intrinsic
end
