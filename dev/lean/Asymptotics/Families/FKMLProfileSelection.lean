module

public import Asymptotics.Families.FKMLGlobalAttainment
public import Asymptotics.Families.FKMLGlobalConsistency
public import Asymptotics.Families.FKMLGlobalDistinct
public import Asymptotics.Families.FKMLFractionalPair
import all Asymptotics.Families.FKMLGlobalAttainment
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable maximization under a closed FKML shape restriction

Any positive product level is confined to a compact box. Intersecting
this box with the closed shape restriction preserves attainment. If all
products vanish, every admissible candidate maximizes the likelihood.
The unrestricted exclusion bound gives consistency because the true
parameter remains admissible.

## Deviations
Attainment is almost sure from sample size three onward under fractional
truth. Consistency only requires the constraint to include the truth.
-/

public section
noncomputable section
open Set MeasureTheory Filter Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ} {C : Set (ℝ × ℝ)}

private theorem attainment {S : Set Chart} (hS : IsClosed S) (hne : (domain ∩ S).Nonempty)
    {n : ℕ} (hn : 3 ≤ n) (x : Fin n → ℝ) (hx : Function.Injective x) :
    ∃ q ∈ domain ∩ S, IsMaxOn (fun z ↦ ∏ i, density (x i) z) (domain ∩ S) q := by
  let F := fun z ↦ ∏ i, density (x i) z
  by_cases hp : ∃ z ∈ domain ∩ S, 0 < F z
  · obtain ⟨z,hz,hpos⟩ := hp
    obtain ⟨K,hk,hs,hcover⟩ := level_box hn x hx hpos
    have hz' : z ∈ K ∩ S := ⟨hcover z hz.1 le_rfl,hz.2⟩
    obtain ⟨a,_,hm⟩ := exists_compact_rule (hk.inter_right hS) ⟨z,hz'⟩
      (fun _ h ↦ hs h.1) n
    refine ⟨a x,⟨hs (hm x).1.1,(hm x).1.2⟩,isMaxOn_iff.mpr fun q hq ↦ ?_⟩
    rcases le_total (F z) (F q) with he | he
    · exact (hm x).2 ⟨hcover q hq.1 he,hq.2⟩
    exact he.trans ((hm x).2 hz')
  obtain ⟨q,hq⟩ := hne
  refine ⟨q,hq,isMaxOn_iff.mpr fun z hz ↦ ?_⟩
  have hz' : F z ≤ 0 := le_of_not_gt fun h ↦ hp ⟨z,hz,h⟩
  exact hz'.trans (Finset.prod_nonneg fun _ _ ↦ density_nonneg hq.1 _)

theorem selection (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hclosed : IsClosed C) (hmem : (t, r) ∈ C) :
    ∃ m : EstimatorSequence Ω Chart, ∀ᵐ w ∂P, ∀ n ≥ 3,
      m.estimate n w ∈ domain ∩ {q | q.2 ∈ C} ∧
      IsMaxOn (extendedTotal (leftGaps s t r) logE n w) (domain ∩ {q | q.2 ∈ C})
        (m.estimate n w) := by
  let S := {q : Chart | q.2 ∈ C}
  have hS : IsClosed S := hclosed.preimage continuous_snd
  have hne : (domain ∩ S).Nonempty := ⟨trueParam t r,true_mem ht hr,hmem⟩
  have hs : domain ∩ S ⊆ domain := inter_subset_left
  let := (domain_locallyClosed.inter hS.isLocallyClosed).locallyCompactSpace
  have hσ : IsSigmaCompact (domain ∩ S) := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  choose a ha hmax using exists_measurable_product_argmax_when_attained hσ hne
    (fun _ hq ↦ density_nonneg (hs hq)) (density_usc.mono fun _ h ↦ ⟨h.1,hs h.2⟩)
  let sample := leftGaps s t r
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n w ↦ a n (fun i ↦ obs i w),
    fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩,?_⟩
  have he : ∀ᵐ w ∂P, ∀ i, sample.obs i w = obs i w :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [he,distinct_ae ht hr sample] with w hw hd n hn
  let x : Fin n → ℝ := fun i ↦ obs i w
  have hx : Function.Injective x := by
    intro i j hij
    exact Fin.ext (hd ((hw i).trans (hij.trans (hw j).symm)))
  have hl : extendedTotal sample logE n w = fun q ↦ ∑ i, logE (x i) q := by
    funext q
    simp only [extendedTotal,hw]
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (obs i w) q) n).symm
  change a n x ∈ domain ∩ S ∧ IsMaxOn (extendedTotal sample logE n w) (domain ∩ S) (a n x)
  rw [hl]
  exact ⟨(hmax n x).1,(max_log_iff hs (hmax n x).1 x).mpr
    ((hmax n x).2 (attainment hS hne hn x hx))⟩

theorem consistent (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hmem : (t, r) ∈ C) {Q : ℕ → Ω → Chart}
    (h : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ domain ∩ {q | q.2 ∈ C} ∧
      IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2)
        (domain ∩ {q | q.2 ∈ C}) (Q i.1 i.2)) : Consistent P Q (trueParam t r) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have he := global_consistency ht hr (leftGaps s t r) Metric.isOpen_ball
    (Metric.mem_ball_self (x := trueParam t r) hε)
  have hd : ∀ᶠ i in highProbability P, dist (Q i.1 i.2) (trueParam t r) < ε := by
    filter_upwards [h,he] with i hi hall
    exact hall _ hi.1.1 ((hi.2 (show trueParam t r ∈ domain ∩ {q | q.2 ∈ C} from
      ⟨true_mem ht hr,hmem⟩)).trans (le_add_of_nonneg_right zero_le_one))
  simpa only [not_lt] using highProbability_iff.mp hd

end Asymptotics.FKMLProfile
