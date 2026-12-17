module

public import UnivariateML.Family.LomaxEnumeration
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Identifying the winners when the Lomax score bound is attained

On a sample with `k + 1` occupied levels, consider `k` stationary rates in
descending order, each preceded by a point below all candidate heights
and below the exponential height. Minimization between successive rates
(and down to zero for the last one) supplies another `k` stationary rates.
This exhausts the score bound. Compare the listed heights and the
exponential limit to determine every global fit.
-/

@[expose] public section

namespace UnivariateML.LomaxPeaks

open Set Topology Lomax LomaxTwoPoint

variable {n k : ℕ}

/-- The normalized profile extends continuously to the exponential limit. -/
private theorem continuous_profile (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    ContinuousOn (F x) (Ici 0) := by
  rw [show F x = (gap x) ∘ (fun r ↦ r * avg x) from funext (F_eq_gap hn hx)]
  exact (gap_continuousOn hn hx).comp (continuous_id.mul continuous_const).continuousOn
    (fun _ hr ↦ mul_nonneg hr (Lomax.avg_pos hn hx).le)

/-- The left endpoint is either the next rate or zero. -/
private theorem left_endpoint (x : Fin n → ℝ) (r v : Fin k → ℝ)
    (hv : ∀ i, 0 < v i ∧ v i < r i) (ho : ∀ i j, i < j → r j < v i)
    (hl : ∀ i, F x (v i) < 0) (hm : ∀ i j, F x (v i) < F x (r j))
    (i : Fin k) :
    ∃ a : ℝ, 0 ≤ a ∧ a < v i ∧ F x (v i) < F x a ∧ ∀ j, i < j → r j ≤ a := by
  by_cases h : i.val + 1 < k
  · let t : Fin k := ⟨i.val + 1, h⟩
    have hit : i < t := Fin.mk_lt_mk.mpr (Nat.lt_succ_self _)
    refine ⟨r t, ((hv t).1.trans (hv t).2).le, ho i t hit, hm i t, ?_⟩
    intro j hj
    have htj : t ≤ j := Fin.mk_le_mk.mpr (Nat.succ_le_of_lt hj)
    rcases htj.eq_or_lt with h' | h'
    · rw [h']
    exact ((ho t j h').trans (hv t).2).le
  refine ⟨0, le_rfl, (hv i).1, ?_, ?_⟩
  · simpa [F, Ar, avg] using hl i
  intro j hj
  omega

private theorem trough (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (r v : Fin k → ℝ) (hv : ∀ i, 0 < v i ∧ v i < r i)
    (ho : ∀ i j, i < j → r j < v i)
    (hl : ∀ i, F x (v i) < 0) (hm : ∀ i j, F x (v i) < F x (r j))
    (i : Fin k) :
    ∃ t : ℝ, 0 < t ∧ H x t = 0 ∧ F x t ≤ F x (v i) ∧ t < r i ∧ ∀ j, i < j → r j < t := by
  obtain ⟨a, ha, hav, hfa, hleft⟩ := left_endpoint x r v hv ho hl hm i
  have hmem : v i ∈ Icc a (r i) := ⟨hav.le, (hv i).2.le⟩
  obtain ⟨t, ht, hmin⟩ := isCompact_Icc.exists_isMinOn ⟨_, hmem⟩
    ((continuous_profile hn hx).mono (fun _ h ↦ ha.trans h.1))
  have htv : F x t ≤ F x (v i) := hmin hmem
  have hat := ht.1.lt_of_ne (fun h ↦ (htv.trans_lt hfa).ne (congrArg _ h.symm))
  have htr := ht.2.lt_of_ne (fun h ↦ (htv.trans_lt (hm i i)).ne (congrArg _ h))
  have hp := ha.trans_lt hat
  exact ⟨t, hp, stationary_score hn hx hp (hmin.isLocalMin (Icc_mem_nhds hat htr)).deriv_eq_zero,
    htv, htr, fun j hj ↦ (hleft j hj).trans_lt hat⟩

/-- Every stationary rate at or above the exponential height is on the list. -/
private theorem on_list (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hc : (Finset.univ.image x).card = k + 1) (r v : Fin k → ℝ)
    (hv : ∀ i, 0 < v i ∧ v i < r i) (ho : ∀ i j, i < j → r j < v i)
    (hs : ∀ i, H x (r i) = 0) (hl : ∀ i, F x (v i) < 0)
    (hm : ∀ i j, F x (v i) < F x (r j))
    {p : ℝ} (hp : 0 < p) (hz : H x p = 0) (hpF : 0 ≤ F x p) :
    ∃ i, r i = p := by
  choose t ht using trough hn hx r v hv ho hl hm
  have hr : StrictAnti r := fun i j hij ↦ (ho i j hij).trans (hv i).2
  have hanti : StrictAnti t := fun i j hij ↦ ((ht j).2.2.2.1).trans ((ht i).2.2.2.2 j hij)
  have hdis : Disjoint (Finset.univ.image r) (Finset.univ.image t) := by
    apply Finset.disjoint_left.mpr
    intro z h₁ h₂
    obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp h₁
    obtain ⟨j, _, hj⟩ := Finset.mem_image.mp h₂
    exact ((ht j).2.2.1.trans_lt (hm j i)).ne (congrArg (F x) hj)
  by_contra h
  have hnew : p ∉ Finset.univ.image r ∪ Finset.univ.image t := by
    intro hmem
    rcases Finset.mem_union.mp hmem with hmem | hmem
    · obtain ⟨i, _, hi⟩ := Finset.mem_image.mp hmem
      exact h ⟨i, hi⟩
    obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp hmem
    exact ((ht i).2.2.1.trans_lt (hl i)).not_ge hpF
  have hb := score_bound hn hx (insert p (Finset.univ.image r ∪ Finset.univ.image t)) (by
    intro z hz'
    rcases Finset.mem_insert.mp hz' with rfl | hmem
    · exact ⟨hp, hz⟩
    rcases Finset.mem_union.mp hmem with hmem | hmem
    · obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp hmem
      exact ⟨(hv i).1.trans (hv i).2, hs i⟩
    obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp hmem
    exact ⟨(ht i).1, (ht i).2.1⟩)
  rw [Finset.card_insert_of_notMem hnew, Finset.card_union_of_disjoint hdis,
    Finset.card_image_of_injective _ hr.injective,
    Finset.card_image_of_injective _ hanti.injective,
    Finset.card_univ, Fintype.card_fin, hc] at hb
  omega

/-- Compare the candidate heights with a nonnegative upper bound `u`
attained by one of them or by the exponential limit. -/
theorem saturated_at (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hc : (Finset.univ.image x).card = k + 1) (r v : Fin k → ℝ)
    (hv : ∀ i, 0 < v i ∧ v i < r i) (ho : ∀ i j, i < j → r j < v i)
    (hs : ∀ i, H x (r i) = 0) (hl : ∀ i, F x (v i) < 0)
    (hm : ∀ i j, F x (v i) < F x (r j))
    {u : ℝ} (hu : 0 ≤ u) (ht : ∀ i, F x (r i) ≤ u)
    (he : u = 0 ∨ ∃ i, F x (r i) = u) :
    winners x = (fun i ↦ (shape x (r i), r i)) '' {i | F x (r i) = u} := by
  have hstat (i : Fin k) : r i ∈ stationary x := ⟨(hv i).1.trans (hv i).2, hs i⟩
  rw [enumerate hn hx]
  refine Subset.antisymm ?_ ?_
  · rintro _ ⟨q, ⟨hq, hf, hmax⟩, rfl⟩
    obtain ⟨i, rfl⟩ := on_list hn hx hc r v hv ho hs hl hm hq.1 hq.2 hf
    refine ⟨i, le_antisymm (ht i) ?_, rfl⟩
    rcases he with rfl | ⟨j, hj⟩
    · exact hf
    exact hj ▸ hmax (hstat j)
  rintro _ ⟨i, hi, rfl⟩
  change F x (r i) = u at hi
  refine ⟨r i, ⟨hstat i, hi.symm ▸ hu, ?_⟩, rfl⟩
  intro q hq
  change F x q ≤ F x (r i)
  rw [hi]
  by_cases hf : 0 ≤ F x q
  · obtain ⟨j, rfl⟩ := on_list hn hx hc r v hv ho hs hl hm hq.1 hq.2 hf
    exact ht j
  exact (le_of_not_ge hf).trans hu

/-- On `k + 1` levels, if `k` stationary rates lie at or below the exponential
height and every intervening trough is lower, the finite MLEs are exactly the
listed fits tying the exponential. The last trough is between zero and the
smallest stationary rate on the list. -/
theorem saturated (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hc : (Finset.univ.image x).card = k + 1) (r v : Fin k → ℝ)
    (hv : ∀ i, 0 < v i ∧ v i < r i) (ho : ∀ i j, i < j → r j < v i)
    (hs : ∀ i, H x (r i) = 0) (hl : ∀ i, F x (v i) < 0)
    (hm : ∀ i j, F x (v i) < F x (r j)) (ht : ∀ i, F x (r i) ≤ 0) :
    winners x = (fun i ↦ (shape x (r i), r i)) '' {i | F x (r i) = 0} := by
  exact saturated_at hn hx hc r v hv ho hs hl hm le_rfl ht (Or.inl rfl)

end UnivariateML.LomaxPeaks
