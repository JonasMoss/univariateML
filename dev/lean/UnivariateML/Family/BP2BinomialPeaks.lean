module

public import UnivariateML.Family.BP2Signs

import Mathlib.Data.Finset.Sort
import Mathlib.Data.Fin.VecNotation
import Mathlib.Topology.Order.IntermediateValue
import Mathlib.Tactic

set_option linter.style.header false

/-!
# At most two strict peaks of the all-free binomial size profile

The Stieltjes transform bounds the number of distinct real zeros of the
forward difference. Opposite nonzero signs at ordered integers give a
distinct zero in each intervening open interval.

## Deviations

The real zero bounds count distinct roots of the forward difference. The
integer peak theorem covers the full sample scope of the written result.
-/

@[expose] public section

open Set MeasureTheory Filter

namespace UnivariateML.BP2

open BinomialSize (mean variance feasible profile)

noncomputable section

variable {n : ℕ} {x : Fin n → ℕ}

def transformZeros (x : Fin n → ℕ) : Set ℝ :=
  {z ∈ Ioi (upper x - 1) | transform x z = 0}

private theorem restricted_kernel_integral (x : Fin n → ℕ) :
    (∫ y in Icc 0 (upper x), kernel x y) = 0 :=
  (setIntegral_eq_integral_of_forall_compl_eq_zero fun _ hy ↦ kernel_eq_zero_off x hy).trans
    (integral_kernel x)

private theorem restricted_kernel_nonzero (x : Fin n → ℕ) (hn : 0 < n)
    (hv : variance x < mean x) : ¬ kernel x =ᵐ[volume.restrict (Icc 0 (upper x))] 0 := by
  intro he
  have hz : (∫ y, y * kernel x y) = 0 := by
    rw [← setIntegral_eq_integral_of_forall_compl_eq_zero
      (s := Icc 0 (upper x)) (f := fun y ↦ y * kernel x y)
      (fun y hy ↦ by rw [kernel_eq_zero_off x hy, mul_zero])]
    apply integral_eq_zero_of_ae
    exact he.mono fun y hy ↦ by change kernel x y = 0 at hy; simp [hy]
  linarith [first_moment_kernel x hn]

private theorem transformZeros_le {s : List ℝ} (hn : 0 < n) (hv : variance x < mean x)
    (hs : Stieltjes.SignSeparated (kernel x) 0 (upper x) s) :
    (transformZeros x).encard ≤ ((s.length - 1 : ℕ) : ℕ∞) := by
  have h := Stieltjes.encard_zeros_le_of_integral_eq_zero (integrable_kernel x).integrableOn
    (restricted_kernel_nonzero x hn hv) hs (restricted_kernel_integral x)
  apply le_trans ?_ h
  apply encard_le_encard_of_injOn (f := fun z : ℝ ↦ z + 1)
  · intro z hz
    refine ⟨sub_lt_iff_lt_add.mp hz.1, ?_⟩
    unfold Stieltjes.transform
    rw [setIntegral_eq_integral_of_forall_compl_eq_zero
      (fun y hy ↦ by rw [kernel_eq_zero_off x hy, zero_div])]
    exact hz.2
  · intro a _ b _ hab
    exact add_right_cancel hab

/-- The real forward-difference extension has at most three distinct zeros. -/
theorem transform_zeros_le_three (x : Fin n → ℕ) (hn : 0 < n)
    (hv : variance x < mean x) : (transformZeros x).encard ≤ 3 := by
  obtain ⟨s, hs, h⟩ := kernel_four_separators x hn
  exact (transformZeros_le hn hv h).trans (by exact_mod_cast (show s.length - 1 ≤ 3 by omega))

/-- When the maximum is at most the mean plus one, there are at most two zeros,
and at equality there is at most one. -/
theorem transform_zeros_near_mean (x : Fin n → ℕ) (hn : 0 < n)
    (hv : variance x < mean x) :
    ((maxCount x : ℝ) ≤ mean x + 1 → (transformZeros x).encard ≤ 2) ∧
      ((maxCount x : ℝ) = mean x + 1 → (transformZeros x).encard ≤ 1) := by
  have he (hm : (maxCount x : ℝ) = mean x + 1) : (transformZeros x).encard ≤ 1 := by
    obtain ⟨s, hs, h⟩ := kernel_two_separators x hn hm
    exact (transformZeros_le hn hv h).trans (by exact_mod_cast (show s.length - 1 ≤ 1 by omega))
  refine ⟨fun hm ↦ hm.lt_or_eq.elim ?_ (fun h ↦ (he h).trans (by norm_num)), he⟩
  intro hm
  obtain ⟨s, hs, h⟩ := kernel_three_separators x hn hm
  exact (transformZeros_le hn hv h).trans (by exact_mod_cast (show s.length - 1 ≤ 2 by omega))

def Opposite (u v : ℝ) : Prop := (u < 0 ∧ 0 < v) ∨ (0 < u ∧ v < 0)

/-- An increasing subsequence with r strict sign alternations. -/
def HasSignChanges (f : ℕ → ℝ) (m r : ℕ) : Prop :=
  ∃ k : Fin (r + 1) → ℕ, StrictMono k ∧ (∀ i, m ≤ k i) ∧
    ∀ i : Fin r, Opposite (f (k i.castSucc)) (f (k i.succ))

private theorem domain_of_feasible (hv : mean x < maxCount x) {N : ℕ}
    (hN : maxCount x ≤ N) : (N : ℝ) ∈ Ioi (upper x - 1) := by
  have h : (maxCount x : ℝ) ≤ N := by exact_mod_cast hN
  exact sub_lt_iff_lt_add.mpr (max_lt (by linarith) (by linarith))

/-- The transform represents the total profile increment at every grid point. -/
theorem increment_at_feasible (hn : 0 < n) (hv : mean x < maxCount x) {N : ℕ}
    (hN : maxCount x ≤ N) : increment x N = (n : ℝ) * transform x N :=
  increment_eq_transform x hn
    (hv.trans_le (by exact_mod_cast hN)) (fun i ↦ (le_maxCount x i).trans hN)

private theorem zero_between (hn : 0 < n) (hv : mean x < maxCount x) {A B : ℕ}
    (hA : maxCount x ≤ A) (hAB : A < B)
    (h : Opposite (increment x A) (increment x B)) :
    ∃ z ∈ Ioo (A : ℝ) (B : ℝ), z ∈ transformZeros x := by
  have hA' : upper x - 1 < (A : ℝ) := domain_of_feasible hv hA
  have hAB' : (A : ℝ) < B := by exact_mod_cast hAB
  have hdom : Icc (A : ℝ) (B : ℝ) ⊆ Ioi (upper x - 1) :=
    fun _ hy ↦ hA'.trans_le hy.1
  have hcont := (continuousOn_transform x).mono hdom
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  unfold Opposite at h
  rw [increment_at_feasible hn hv hA, increment_at_feasible hn hv (hA.trans hAB.le)] at h
  have hz : (0 : ℝ) ∈ transform x '' Ioo (A : ℝ) (B : ℝ) := by
    rcases h with ⟨h₁, h₂⟩ | ⟨h₁, h₂⟩
    · exact intermediate_value_Ioo hAB'.le hcont
        ⟨neg_of_mul_neg_right h₁ hn'.le, pos_of_mul_pos_right h₂ hn'.le⟩
    · exact intermediate_value_Ioo' hAB'.le hcont
        ⟨neg_of_mul_neg_right h₂ hn'.le, pos_of_mul_pos_right h₁ hn'.le⟩
  obtain ⟨z, hz, hzero⟩ := hz
  exact ⟨z, hz, hdom ⟨hz.1.le, hz.2.le⟩, hzero⟩

private theorem sign_changes_le_zeros (hn : 0 < n) (hv : mean x < maxCount x) {r : ℕ}
    (h : HasSignChanges (increment x) (maxCount x) r) :
    (r : ℕ∞) ≤ (transformZeros x).encard := by
  obtain ⟨k, hk, hdom, hsgn⟩ := h
  have hcross (i : Fin r) :
      ∃ z ∈ Ioo (k i.castSucc : ℝ) (k i.succ : ℝ), z ∈ transformZeros x :=
    zero_between hn hv (hdom _) (hk Fin.castSucc_lt_succ) (hsgn i)
  choose q hq hqzero using hcross
  have hqmono : StrictMono q := by
    intro i j hij
    have hfin : i.succ ≤ j.castSucc := by
      change i.val + 1 ≤ j.val
      exact Nat.succ_le_of_lt hij
    exact (hq i).2.trans_le ((by exact_mod_cast hk.monotone hfin :
      (k i.succ : ℝ) ≤ (k j.castSucc : ℝ)).trans (hq j).1.le)
  exact (le_encard_iff_exists_fin_injective _ r).mpr ⟨q, hqzero, hqmono.injective⟩

/-- On feasible integer sizes the forward differences have at most three
strict sign changes, with zero differences ignored. -/
theorem increment_at_most_three_sign_changes (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x) :
    ¬ HasSignChanges (increment x) (maxCount x) 4 := by
  intro h
  have he := (sign_changes_le_zeros hn (mean_lt_maxCount x hn hv) h).trans
    (transform_zeros_le_three x hn hu)
  norm_num at he

/-- A strict peak beats both feasible immediate neighbors. -/
def strictPeaks (x : Fin n → ℕ) : Set ℕ :=
  {N | maxCount x ≤ N ∧ increment x N < 0 ∧
    (maxCount x < N → 0 < increment x (N - 1))}

/-- The increment definition includes the left endpoint and uses only
feasible immediate neighbors. -/
theorem mem_strictPeaks_iff (x : Fin n → ℕ) (N : ℕ) :
    N ∈ strictPeaks x ↔
      N ∈ feasible x ∧ ∀ M ∈ feasible x, (M + 1 = N ∨ N + 1 = M) →
        profile x M < profile x N := by
  simp only [feasible_eq, mem_Ici]
  constructor
  · rintro ⟨hN, hright, hleft⟩
    refine ⟨hN, ?_⟩
    intro M hM hstep
    rcases hstep with he | rfl
    · have hi := hleft (show maxCount x < N by omega)
      unfold increment at hi
      rw [show N - 1 = M by omega, he] at hi
      exact sub_pos.mp hi
    · exact sub_neg.mp hright
  · rintro ⟨hN, h⟩
    refine ⟨hN, sub_neg.mpr (h (N + 1) (by omega) (Or.inr rfl)), ?_⟩
    intro hm
    have he : N - 1 + 1 = N := by omega
    unfold increment
    rw [he]
    exact sub_pos.mpr (h (N - 1) (by omega) (Or.inl he))

private theorem no_ordered_triple {S : Set ℕ}
    (h : ∀ ⦃A B C⦄, A ∈ S → B ∈ S → C ∈ S → A < B → B < C → False) :
    S.encard ≤ 2 := by
  by_contra! h'
  have h₃ : (3 : ℕ∞) ≤ S.encard :=
    (ENat.add_one_le_iff (show (2 : ℕ∞) ≠ ⊤ by norm_num)).mpr h'
  obtain ⟨T, hTS, hT⟩ := exists_subset_encard_eq h₃
  have hf : T.Finite := finite_of_encard_eq_coe (k := 3) hT
  have hc : hf.toFinset.card = 3 :=
    ENat.natCast_inj.mp (hf.encard_eq_coe_toFinset_card.symm.trans hT)
  let q := hf.toFinset.orderEmbOfFin hc
  have hq (i : Fin 3) : q i ∈ S := hTS (hf.mem_toFinset.mp (Finset.orderEmbOfFin_mem _ _ i))
  exact h (hq 0) (hq 1) (hq 2) (q.strictMono (by decide)) (q.strictMono (by decide))

private theorem four_changes_of_signs {f : ℕ → ℝ} {m A B C D E : ℕ} (hA : m ≤ A)
    (hAB : A < B) (hBC : B < C) (hCD : C < D) (hDE : D < E)
    (ha : f A < 0) (hb : 0 < f B) (hc : f C < 0) (hd : 0 < f D) (he : f E < 0) :
    HasSignChanges f m 4 := by
  refine ⟨![A, B, C, D, E], Fin.strictMono_iff_lt_succ.mpr ?_, ?_, ?_⟩
  · intro i
    fin_cases i <;> assumption
  · intro i
    fin_cases i
    · exact hA
    · exact hA.trans hAB.le
    · exact hA.trans (hAB.trans hBC).le
    · exact hA.trans (hAB.trans (hBC.trans hCD)).le
    · exact hA.trans (hAB.trans (hBC.trans (hCD.trans hDE))).le
  · intro i
    fin_cases i <;> first | exact Or.inl ⟨ha, hb⟩ | exact Or.inr ⟨hb, hc⟩ |
      exact Or.inl ⟨hc, hd⟩ | exact Or.inr ⟨hd, he⟩

/-- The integer binomial size profile has at most two strict local maxima. -/
theorem strict_peaks_le_two (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x) :
    (strictPeaks x).encard ≤ 2 := by
  apply no_ordered_triple
  rintro A B C ⟨hA, ha, _⟩ ⟨hB, hb, hb'⟩ ⟨_, hc, hc'⟩ hAB hBC
  have hposB := hb' (hA.trans_lt hAB)
  have hposC := hc' (hB.trans_lt hBC)
  have hAB' : A < B - 1 := by
    by_contra! h
    have he : B - 1 = A := by omega
    exact ha.not_ge (he ▸ hposB).le
  have hBC' : B < C - 1 := by
    by_contra! h
    have he : C - 1 = B := by omega
    exact hb.not_ge (he ▸ hposC).le
  exact increment_at_most_three_sign_changes x hn hv hu
    (four_changes_of_signs hA hAB' (by omega : B - 1 < B) hBC' (by omega : C - 1 < C)
      ha hposB hb hposC hc)

/-- At most one strict peak can lie in the interior when the maximum count
is at most the mean plus one. -/
theorem interior_strict_peaks_le_one (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x)
    (hm : (maxCount x : ℝ) ≤ mean x + 1) :
    ({N ∈ strictPeaks x | maxCount x < N} : Set ℕ).encard ≤ 1 := by
  have hordered : ∀ ⦃A B⦄, A ∈ strictPeaks x → B ∈ strictPeaks x →
      maxCount x < A → A < B → False := by
    intro A B hA hB hAm hAB
    have ha := hA.2.1
    have ha' := hA.2.2 hAm
    have hb := hB.2.1
    have hb' := hB.2.2 (hAm.trans hAB)
    have hAB' : A < B - 1 := by
      by_contra! h
      have he : B - 1 = A := by omega
      exact ha.not_ge (he ▸ hb').le
    have hchanges : HasSignChanges (increment x) (maxCount x) 3 := by
      refine ⟨![A - 1, A, B - 1, B], Fin.strictMono_iff_lt_succ.mpr ?_, ?_, ?_⟩
      · intro i
        fin_cases i
        · change A - 1 < A
          omega
        · exact hAB'
        · change B - 1 < B
          omega
      · intro i
        fin_cases i
        · change maxCount x ≤ A - 1
          omega
        · exact hAm.le
        · exact (hAm.trans hAB').le
        · exact (hAm.trans hAB).le
      · intro i
        fin_cases i <;> first | exact Or.inr ⟨ha', ha⟩ | exact Or.inl ⟨ha, hb'⟩ |
          exact Or.inr ⟨hb', hb⟩
    have hz := (sign_changes_le_zeros hn (mean_lt_maxCount x hn hv) hchanges).trans
      ((transform_zeros_near_mean x hn hu).1 hm)
    norm_num at hz
  apply encard_le_one_iff.mpr
  intro A B hA hB
  rcases lt_trichotomy A B with h | h | h
  · exact (hordered hA.1 hB.1 hA.2 h).elim
  · exact h
  · exact (hordered hB.1 hA.1 hB.2 h).elim

def maximizingSizes (x : Fin n → ℕ) : Set ℕ :=
  {N ∈ feasible x | IsMaxOn (profile x) (feasible x) N}

/-- Each contiguous run of maximizing integers is represented by its first size. -/
def maximizingRunStarts (x : Fin n → ℕ) : Set ℕ :=
  {N ∈ maximizingSizes x | N = maxCount x ∨ N - 1 ∉ maximizingSizes x}

private theorem profile_lt_of_not_maximizing {A B : ℕ} (hA : A ∈ maximizingSizes x)
    (hB : maxCount x ≤ B) (hnB : B ∉ maximizingSizes x) : profile x B < profile x A := by
  have hf : B ∈ feasible x := by rwa [feasible_eq]
  refine lt_of_le_of_ne (hA.2 hf) fun he ↦ hnB ⟨hf, ?_⟩
  exact fun _ h ↦ (hA.2 h).trans_eq he.symm

private theorem run_departure {A B : ℕ} (hA : A ∈ maximizingSizes x)
    (hB : B ∉ maximizingSizes x) (hAB : A ≤ B) :
    ∃ D, A ≤ D ∧ D < B ∧ increment x D < 0 := by
  let S := maximizingSizes x ∩ Icc A B
  have hS : S.Finite := (finite_Icc _ _).subset inter_subset_right
  have hSA : A ∈ S := ⟨hA, le_rfl, hAB⟩
  obtain ⟨D, hD, hmax⟩ := Finset.exists_max_image hS.toFinset id
    (hS.toFinset_nonempty.mpr ⟨A, hSA⟩)
  have hD' := hS.mem_toFinset.mp hD
  have hlt : D < B := lt_of_le_of_ne hD'.2.2 (fun h ↦ hB (h ▸ hD'.1))
  have hnD : D + 1 ∉ maximizingSizes x := by
    intro hd
    have h' := hmax (D + 1) (hS.mem_toFinset.mpr ⟨hd, by have := hD'.2.1; omega, by omega⟩)
    exact (Nat.not_succ_le_self D) h'
  have hmA : maxCount x ≤ A := by
    have hf := hA.1
    rw [feasible_eq] at hf
    exact hf
  exact ⟨D, hD'.2.1, hlt, sub_neg.mpr
    (profile_lt_of_not_maximizing hD'.1 (by have := hD'.2.1; omega) hnD)⟩

/-- Global maximizing sizes form at most two contiguous runs. -/
theorem maximizing_runs_le_two (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x) :
    (maximizingRunStarts x).encard ≤ 2 := by
  apply no_ordered_triple
  rintro A B C ⟨hA, _⟩ ⟨hB, hB'⟩ ⟨hC, hC'⟩ hAB hBC
  have hmA : maxCount x ≤ A := by
    have hf := hA.1
    rw [feasible_eq] at hf
    exact hf
  have hnB := hB'.resolve_left (by omega)
  have hnC := hC'.resolve_left (by omega)
  obtain ⟨D, hAD, hDB, hd⟩ := run_departure hA hnB (by omega)
  obtain ⟨E, hBE, hEC, he⟩ := run_departure hB hnC (by omega)
  obtain ⟨U, hU⟩ := (BinomialSize.finite_profile_maximizers_of_underdispersion x hn hu).2.bddAbove
  have hCU : C ≤ U := hU hC
  obtain ⟨F, hCF, _, hf⟩ := run_departure hC
    (B := U + 1) (fun h ↦ Nat.not_succ_le_self _ (hU h)) (by omega)
  have hb : 0 < increment x (B - 1) := by
    unfold increment
    rw [show B - 1 + 1 = B by omega]
    exact sub_pos.mpr (profile_lt_of_not_maximizing hB (by omega) hnB)
  have hc : 0 < increment x (C - 1) := by
    unfold increment
    rw [show C - 1 + 1 = C by omega]
    exact sub_pos.mpr (profile_lt_of_not_maximizing hC (by omega) hnC)
  exact increment_at_most_three_sign_changes x hn hv hu
    (four_changes_of_signs (hmA.trans hAD) hDB (by omega : B - 1 < E) hEC
      (by omega : C - 1 < F) hd hb he hc hf)

end
end UnivariateML.BP2
