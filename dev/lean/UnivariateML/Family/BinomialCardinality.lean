module

public import UnivariateML.Family.BinomialRational
public import UnivariateML.Family.BP3BinomialWinners
public import UnivariateML.Family.Base7Binomial
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact cardinality of the all-free binomial MLE set

The rational scan includes both endpoints, agrees with the global
maximizing set, and counts each maximizing size exactly once.

## Deviations

The count concerns joint maximizers on the integer size grid. The separate
questions about zeros of the continuous score and unimodality for samples
of length at most twenty are not used here.
-/

@[expose] public section

open Set

namespace UnivariateML.BinomialSize

open Discrete.Binomial (sampleLikelihood)

variable {n : ℕ} (x : Fin n → ℕ)

def jointWinners : Set (ℕ × ℝ) :=
  {q ∈ parameterDomain | IsMaxOn (fun q ↦ sampleLikelihood x q.1 q.2) parameterDomain q}

/-- None represents infinitely many fits. A finite result includes zero. -/
def mleCount : Option ℕ :=
  if ∀ i, x i = 0 then none
  else if rationalVariance x < rationalMean x then some (scanSizes x (scanBound x)).card
  else some 0

theorem scanSizes_global (hn : 0 < n) (hμ : 0 < mean x) (hv : variance x < mean x) :
    (↑(scanSizes x (scanBound x)) : Set ℕ) = BP2.maximizingSizes x := by
  rw [scanSizes_eq x hn hμ]
  have hB : scanBound x ∈ feasible x :=
    fun i ↦ (Finset.le_sup (Finset.mem_univ i)).trans (scanBound_gt x).le
  have htail (N : ℕ) (h : scanBound x < N) : profile x N < profile x (scanBound x) :=
    profile_strictAnti_tail x hn hμ hv (mem_Ici.mpr le_rfl) (mem_Ici.mpr h.le) h
  ext N
  constructor
  · rintro ⟨hN, _, hm⟩
    refine ⟨hN, fun M hM ↦ ?_⟩
    rcases le_or_gt M (scanBound x) with h|h
    · exact hm ⟨hM, h⟩
    · exact (htail M h).le.trans (hm ⟨hB, le_rfl⟩)
  · rintro ⟨hN, hm⟩
    exact ⟨hN, le_of_not_gt (fun h ↦ (htail N h).not_ge (hm hB)), fun _ h ↦ hm h.1⟩

theorem exact_scan (hn : 0 < n) (hμ : 0 < mean x) (hv : variance x < mean x) :
    let S := scanSizes x (scanBound x)
    jointWinners x = (fun N : ℕ ↦ (N, mean x / N)) '' (S : Set ℕ) ∧
    (jointWinners x).encard = S.card ∧ S.Nonempty := by
  intro S
  have he : jointWinners x = (fun N : ℕ ↦ (N, mean x / N)) '' (S : Set ℕ) := by
    dsimp only [S]
    rw [scanSizes_global x hn hμ hv]
    exact joint_maximizers_eq_profile_graph x hn hμ
  have hi : Function.Injective (fun N : ℕ ↦ (N, mean x / N)) :=
    fun _ _ h ↦ congrArg Prod.fst h
  refine ⟨he, by rw [he, hi.encard_image, Set.encard_coe_eq_coe_finsetCard], ?_⟩
  have hw : (jointWinners x).Nonempty := (joint_mle_iff_underdispersion x hn hμ).mpr hv
  rw [he, Set.image_nonempty] at hw
  exact hw

private theorem positive_mean (hn : 0 < n) (hz : ¬ ∀ i, x i = 0) : 0 < mean x := by
  obtain ⟨i, hi⟩ := not_forall.mp hz
  exact div_pos (Finset.sum_pos' (fun _ _ ↦ Nat.cast_nonneg _)
    ⟨i, Finset.mem_univ _, Nat.cast_pos.mpr (Nat.pos_of_ne_zero hi)⟩) (Nat.cast_pos.mpr hn)

theorem jointWinners_le_four (hn : 0 < n) (hμ : 0 < mean x) :
    (jointWinners x).encard ≤ 4 := by
  obtain ⟨_, hc, hp⟩ := Base7Binomial.all_free_maximizer_branches hn x
  obtain ⟨hg, ha, _⟩ := hp hμ
  by_cases hv : variance x < mean x
  · by_cases hpv : 0 < variance x
    · unfold jointWinners
      rw [hg]
      exact (Set.encard_image_le _ _).trans (BP2.maximizing_sizes_le_four x hn hpv hv)
    · have hsum : (∑ i, ((x i : ℝ) - mean x) ^ 2) = 0 := by
        have hs : 0 ≤ ∑ i, ((x i : ℝ) - mean x) ^ 2 := by positivity
        exact le_antisymm (le_of_not_gt fun h ↦ hpv (div_pos h (Nat.cast_pos.mpr hn))) hs
      have he (i) : (x i : ℝ) = mean x :=
        sub_eq_zero.mp (sq_eq_zero_iff.mp ((Finset.sum_eq_zero_iff_of_nonneg
          (fun j _ ↦ sq_nonneg ((x j : ℝ) - mean x))).mp hsum i (Finset.mem_univ i)))
      let j : Fin n := ⟨0, hn⟩
      have hj : 0 < x j := Nat.cast_pos (α := ℝ) |>.mp ((he j).symm ▸ hμ)
      unfold jointWinners
      rw [hc (x j) hj (fun i ↦ Nat.cast_injective (R := ℝ) ((he i).trans (he j).symm)),
        Set.encard_singleton]
      norm_num
  · have he : jointWinners x = ∅ := Set.not_nonempty_iff_eq_empty.mp (fun h ↦ hv (ha.mp h))
    simp [he]

/-- The rational procedure counts all global joint maximizers in every regime. -/
theorem mleCount_correct (hn : 0 < n) :
    (jointWinners x).encard = ((mleCount x).map (fun k ↦ (k : ℕ∞))).getD ⊤ := by
  unfold mleCount
  split
  · rename_i hz
    have he : jointWinners x = {q ∈ parameterDomain | q.1 = 0 ∨ q.2 = 0} :=
      (Base7Binomial.all_free_maximizer_branches hn x).1 hz
    rw [he]
    exact encard_eq_top_iff.mpr (infinite_of_injective_forall_mem
      (f := fun N : ℕ ↦ (N, (0 : ℝ))) (fun _ _ h ↦ congrArg Prod.fst h)
        (fun _ ↦ ⟨⟨trivial, le_rfl, zero_le_one⟩, Or.inr rfl⟩))
  · rename_i hz
    have hμ := positive_mean x hn hz
    have hiff : rationalVariance x < rationalMean x ↔ variance x < mean x := by
      rw [← Rat.cast_lt (K := ℝ), cast_rationalMean, cast_rationalVariance]
    split
    · rename_i hv
      exact (exact_scan x hn hμ (hiff.mp hv)).2.1
    · rename_i hv
      have he : jointWinners x = ∅ := Set.not_nonempty_iff_eq_empty.mp
        (fun h ↦ hv (hiff.mpr ((joint_mle_iff_underdispersion x hn hμ).mp h)))
      simp [he]

theorem unique_iff_count_one (hn : 0 < n) :
    (∃ q, jointWinners x = {q}) ↔ mleCount x = some 1 := by
  rw [← encard_eq_one, mleCount_correct x hn]
  cases mleCount x with
  | none => simp
  | some k => simp

end UnivariateML.BinomialSize
