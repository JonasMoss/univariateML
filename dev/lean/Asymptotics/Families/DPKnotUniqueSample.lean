module

public import Asymptotics.Families.DPKnotUnique
public import Asymptotics.Endpoint.OrderedArrivals
import Mathlib.Order.Interval.Finset.Fin

set_option linter.style.header false

/-!
# Double Pareto, iid sample transfer

For n+1 independent standard exponential observations, form the normalized
spacings of the increasing order statistics. The two finite reports use
exactly these n+1 coordinates. Their joint distribution is the same as on
the infinite exponential coupling at every sample size.

## Deviations

The input is the signed, standardized log sample at one-sided truth.
The report does not include the Gaussian fluctuation of the surviving rate.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real Set
namespace Asymptotics.DPKnot
open Twopiece4GedPathLaw

theorem pick_congr {S : Set ℕ} {v u : ℕ → ℝ} (h : ∀ m ∈ S, v m = u m) :
    pick S v = pick S u := by
  classical
  have hw (k) : Wins S v k ↔ Wins S u k := by
    constructor
    · rintro ⟨hk,hk'⟩
      exact ⟨hk,fun m hm ↦ by rw [← h k hk, ← h m hm]; exact hk' m hm⟩
    · rintro ⟨hk,hk'⟩
      exact ⟨hk,fun m hm ↦ by rw [h k hk, h m hm]; exact hk' m hm⟩
  have he (k) : (Wins S v k ∨ ¬∃ m, Wins S v m) ↔ (Wins S u k ∨ ¬∃ m, Wins S u m) := by
    simp only [hw]
  apply le_antisymm
  · exact Nat.find_min' (eligible S v) ((he _).mpr (Nat.find_spec (eligible S u)))
  · exact Nat.find_min' (eligible S u) ((he _).mp (Nat.find_spec (eligible S v)))

theorem left_congr {e f : ℕ → ℝ} {n m : ℕ} (h : ∀ i < n, e i = f i) (hm : m ≤ n) :
    left e (n + 1) m = left f (n + 1) m := by
  refine Finset.sum_congr rfl fun i hi ↦ ?_
  rw [h i ((Finset.mem_range.mp hi).trans_le hm)]

theorem reports_congr {n : ℕ} {w u : ℕ → ℝ} (h : ∀ i < n + 1, w i = u i) :
    sampleReports n w = sampleReports n u := by
  have hs (i) (hi : i < n) : spacings w i = spacings u i :=
    h (i + 1) (Nat.succ_lt_succ hi)
  have hm (i) (hi : i ≤ n) := (prefix_eq hs hi).1
  have hl (i) (hi : i ≤ n) := left_congr hs hi
  have hf (i) (hi : i ≤ n) : freeScore (spacings w) n i = freeScore (spacings u) n i := by
    unfold freeScore
    rw [hm i hi, hm n le_rfl, hl i hi]
  have hg (i) (hi : i ≤ n) : heldScore (spacings w) n i = heldScore (spacings u) n i := by
    unfold heldScore heldWidth
    rw [hm i hi, hl i hi]
  have hef : finitePick freeScore n (spacings w) = finitePick freeScore n (spacings u) :=
    pick_congr (S := Iic n) hf
  have heg : finitePick heldScore n (spacings w) = finitePick heldScore n (spacings u) :=
    pick_congr (S := Iic n) hg
  have hfr := (finite_pick_wins freeScore n (spacings u)).1
  have hgr := (finite_pick_wins heldScore n (spacings u)).1
  unfold sampleReports trialReports report freeWidth freeGain heldWidth
  dsimp only
  rw [hef, heg, h 0 (Nat.succ_pos n), hm n le_rfl, hm _ hfr, hm _ hgr, hl _ hfr, hl _ hgr,
    hf _ hfr, hg _ hgr]

/-- Embed a finite spacing vector using arbitrary zero padding. -/
def extend {n : ℕ} (x : Fin n → ℝ) (k : ℕ) := if hk : k < n then x ⟨k,hk⟩ else 0

theorem measurable_extend (n : ℕ) : Measurable (extend (n := n)) := by
  apply Measurable.of_eval
  intro k
  by_cases hk : k < n
  · simp only [extend,dite_eq_left hk]
    exact measurable_pi_apply _
  · simp only [extend,dite_eq_right hk]
    exact measurable_const

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def samplePath (s : IIDSample P (expMeasure 1)) (n : ℕ) (ω : Ω) :=
  extend (normalizedSpacings (n + 1) (OrderedArrivals.ordered s (n + 1) ω))

/-- Distributional identity for every statistic of the normalized spacing
prefix. This includes the regular score and the entire knot profile. -/
theorem iid_transfer {α : Type*} [MeasurableSpace α]
    (s : IIDSample P (expMeasure 1)) (n : ℕ) {F : (ℕ → ℝ) → α}
    (hf : Measurable F) (hc : ∀ x y : ℕ → ℝ, (∀ i < n + 1, x i = y i) → F x = F y) :
    IdentDistrib (fun ω ↦ F (samplePath s n ω)) F P stdExpSpace := by
  have hs := hasLaw_normalizedSpacings_orderStatistic
    (E := fun i : Fin (n + 1) ↦ s.obs i)
    (s.independent.precomp Fin.val_injective) (fun i ↦ s.law i)
  have ht : HasLaw (fun x : ℕ → ℝ ↦ fun i : Fin (n + 1) ↦ x i.val)
      (Measure.pi fun _ : Fin (n + 1) ↦ expMeasure 1) stdExpSpace :=
    ⟨(Measurable.of_eval fun i ↦ measurable_pi_apply i.val).aemeasurable,prefix_law _⟩
  have he := (hs.identDistrib ht).comp (hf.comp (measurable_extend (n + 1)))
  have heq : (F ∘ extend) ∘ (fun x : ℕ → ℝ ↦ fun i : Fin (n + 1) ↦ x i.val) = F := by
    funext x
    apply hc
    intro i hi
    simp [extend,hi]
  rw [heq] at he
  exact he

noncomputable def orderedReports (s : IIDSample P (expMeasure 1)) (n : ℕ) (ω : Ω) :=
  sampleReports n (samplePath s n ω)

theorem ordered_reports_identDistrib (s : IIDSample P (expMeasure 1)) (n : ℕ) :
    IdentDistrib (orderedReports s n) (sampleReports n) P stdExpSpace :=
  iid_transfer s n (measurable_sampleReports n) (fun _ _ h ↦ reports_congr h)

/-- Joint weak limit of the two knot reports computed on the same iid
standard exponential sample. -/
theorem iid_law (s : IIDSample P (expMeasure 1)) :
    TendstoInDistribution (orderedReports s) atTop (fun w ↦ (limitReport w,limitReport w))
      (fun _ ↦ P) stdExpSpace := by
  refine ⟨fun n ↦ (ordered_reports_identDistrib s n).aemeasurable_fst,
    spacing_law.aemeasurable_limit, spacing_law.tendsto.congr' ?_⟩
  exact Eventually.of_forall fun n ↦ Subtype.ext (ordered_reports_identDistrib s n).map_eq.symm

#print axioms iid_law


/-! ### Actual sample distances from the knot -/

section Distances

variable {n : ℕ}

/-- All normalized spacings of an increasing vector, padded after the last. -/
noncomputable def code (y : Fin (n + 1) → ℝ) :=
  extend (normalizedSpacings (n + 1) y)

theorem code_zero (y : Fin (n + 1) → ℝ) :
    code y 0 = (n + 1 : ℝ) * y 0 := by
  simp only [code,extend,dite_eq_left (Nat.succ_pos n)]
  simpa only [Nat.cast_add, Nat.cast_one] using! normalizedSpacings_zero n y

theorem code_step (y : Fin (n + 1) → ℝ) (k : Fin n) :
    spacings (code y) k = ((n : ℝ) - k) * (y k.succ - y k.castSucc) := by
  simp only [spacings,code,extend,dite_eq_left (Nat.succ_lt_succ k.isLt)]
  simpa only [Nat.cast_sub k.isLt.le] using! normalizedSpacings_castSucc_succ n y k

theorem code_sum (y : Fin (n + 1) → ℝ) :
    code y 0 + mass (spacings (code y)) n = ∑ i, y i := by
  rw [← sum_normalizedSpacings, Fin.sum_univ_succ,
    mass, ← Fin.sum_univ_eq_sum_range]
  congr 1
  · apply Finset.sum_congr rfl
    intro i _
    simp only [spacings, code, extend, dite_eq_left (Nat.succ_lt_succ i.isLt)]
    rfl

theorem left_step (y : Fin (n + 1) → ℝ) (k : Fin n) :
    left (spacings (code y)) (n + 1) k.succ =
    left (spacings (code y)) (n + 1) k.castSucc +
      (k + 1 : ℝ) * (y k.succ - y k.castSucc) := by
  unfold left
  simp only [Fin.val_succ, Fin.val_castSucc, Finset.sum_range_succ, code_step,
    Nat.cast_add, Nat.cast_one, add_sub_add_right_eq_sub]
  have h : 0 < (n : ℝ) - k := sub_pos.mpr (by exact_mod_cast k.isLt)
  field_simp

theorem code_threshold (y : Fin (n + 1) → ℝ) (k : Fin (n + 1)) :
    code y 0 + mass (spacings (code y)) k + left (spacings (code y)) (n + 1) k =
    (n + 1 : ℝ) * y k := by
  induction k using Fin.induction with
  | zero => simp [mass,left,code_zero]
  | succ i ih =>
    rw [left_step]
    unfold mass at ih ⊢
    rw [Fin.val_succ, Finset.sum_range_succ, code_step]
    rw [Fin.val_castSucc] at ih ⊢
    linarith

theorem ordered_step (y : Fin (n + 1) → ℝ) (hy : Monotone y) (k : Fin n) :
    (∑ i, max (y k.succ - y i) 0) =
    (∑ i, max (y k.castSucc - y i) 0) + (k + 1 : ℝ) * (y k.succ - y k.castSucc) := by
  have hi (i : Fin (n + 1)) :
      max (y k.succ - y i) 0 - max (y k.castSucc - y i) 0 =
      if i ≤ k.castSucc then y k.succ - y k.castSucc else 0 := by
    by_cases h : i ≤ k.castSucc
    · have h₁ := hy h
      have h₂ := hy (h.trans k.castSucc_lt_succ.le)
      rw [ite_eq_left h, max_eq_left (sub_nonneg.mpr h₂), max_eq_left (sub_nonneg.mpr h₁)]
      ring
    · have h' : k.succ ≤ i := lt_of_not_ge h
      rw [ite_eq_right h, max_eq_right (sub_nonpos.mpr (hy h')),
        max_eq_right (sub_nonpos.mpr (hy (le_of_not_ge h))), sub_self]
  apply sub_eq_iff_eq_add'.mp
  rw [← Finset.sum_sub_distrib]
  simp_rw [hi]
  rw [← Finset.sum_filter]
  have hset : Finset.univ.filter (fun i ↦ i ≤ k.castSucc) = Finset.Iic k.castSucc := by
    ext i; simp
  rw [hset, Finset.sum_const, Fin.card_Iic, nsmul_eq_mul, Fin.val_castSucc,
    Nat.cast_add, Nat.cast_one]

theorem code_left (y : Fin (n + 1) → ℝ) (hy : Monotone y) (k : Fin (n + 1)) :
    left (spacings (code y)) (n + 1) k = ∑ i, max (y k - y i) 0 := by
  induction k using Fin.induction with
  | zero =>
    have h (i : Fin (n + 1)) : y 0 - y i ≤ 0 := sub_nonpos.mpr (hy (Fin.zero_le i))
    simp [left,max_eq_right (h _)]
  | succ i ih => rw [left_step, ih, ordered_step y hy]

theorem code_right (y : Fin (n + 1) → ℝ) (hy : Monotone y) (k : Fin (n + 1)) :
    mass (spacings (code y)) n - mass (spacings (code y)) k =
      ∑ i, max (y i - y k) 0 := by
  have hd (i : Fin (n + 1)) : max (y i - y k) 0 = y i - y k + max (y k - y i) 0 := by
    rcases le_total (y i) (y k) with h | h
    · rw [max_eq_right (sub_nonpos.mpr h), max_eq_left (sub_nonneg.mpr h)]
      ring
    · rw [max_eq_left (sub_nonneg.mpr h), max_eq_right (sub_nonpos.mpr h), add_zero]
  simp_rw [hd]
  rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, Nat.cast_add, Nat.cast_one,
    ← code_left y hy, ← code_sum, ← code_threshold]
  ring

omit [IsProbabilityMeasure P] in
/-- Simultaneous exact identities for the threshold and the total left
and right distances in (1), for every realized sample and every knot. -/
theorem sample_identities (s : IIDSample P (expMeasure 1)) (ω : Ω) (k : Fin (n + 1)) :
    let x := fun i : Fin (n + 1) ↦ s.obs i ω
    let t := TauCeti.orderStatistic k x
    let w := samplePath s n ω
    let e := spacings w
    w 0 + mass e k + left e (n + 1) k = (n + 1 : ℝ) * t ∧
    left e (n + 1) k = ∑ i, max (t - x i) 0 ∧
    mass e n - mass e k = ∑ i, max (x i - t) 0 := by
  let x := fun i : Fin (n + 1) ↦ s.obs i ω
  let y := x ∘ Tuple.sort x
  have hy : Monotone y := Tuple.monotone_sort x
  have hxy : OrderedArrivals.ordered s (n + 1) ω = y := by
    funext i
    exact TauCeti.orderStatistic_def i x
  simp only [samplePath,hxy,TauCeti.orderStatistic_def]
  exact ⟨code_threshold y k, (code_left y hy k).trans
    (Equiv.sum_comp (Tuple.sort x) (fun i ↦ max (y k - x i) 0)), (code_right y hy k).trans
    (Equiv.sum_comp (Tuple.sort x) (fun i ↦ max (x i - y k) 0))⟩

#print axioms sample_identities

end Distances

end Asymptotics.DPKnot
