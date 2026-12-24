module

public import Asymptotics.Families.FKMLProfileSelection
public import Asymptotics.Families.FKMLJointLimit
import all Asymptotics.Families.FKMLProfileSelection
import Mathlib.Tactic

set_option linter.style.header false

/-! # Measurable selection and local transfer for restricted FKML fits

A closed restriction on the ordinary parameters remains closed on every
compact trapping box. A maximizer is therefore measurable and attainable
almost surely under fractional truth. The local restriction is the preimage
under the inverse chart, which allows constraints coupling both endpoints
and both shapes.

## Deviations
Consistency and local maximization require only that the restriction
contain the truth. Attainment also requires closedness.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLHeld

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r : ℝ} {S : Set Chart} {Q : ℕ → Ω → Chart}

def Held (s : IIDSample P unitLaw) (t r : ℝ) (S : Set Chart) (Q : ℕ → Ω → Chart) :
    Prop :=
  ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ domain ∩ S ∧
    IsMaxOn (extendedTotal (leftGaps s t r) logE i.1 i.2)
      (domain ∩ S) (Q i.1 i.2)

variable [IsProbabilityMeasure P]


def location : Set Chart := {q | q.1.1 = 1}

def scaleOnly (t : ℝ) : Set Chart := {q | q.1.2 = t}

def both (t : ℝ) : Set Chart := location ∩ scaleOnly t

theorem location_closed : IsClosed location :=
  isClosed_eq continuous_fst.fst continuous_const

theorem scaleOnly_closed (t : ℝ) : IsClosed (scaleOnly t) :=
  isClosed_eq continuous_fst.snd continuous_const

theorem both_closed (t : ℝ) : IsClosed (both t) :=
  location_closed.inter (scaleOnly_closed t)

theorem location_mem (t r : ℝ) : trueParam t r ∈ location := rfl

theorem scaleOnly_mem (t r : ℝ) : trueParam t r ∈ scaleOnly t := rfl

theorem both_mem (t r : ℝ) : trueParam t r ∈ both t := ⟨rfl,rfl⟩

theorem selection (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hS : IsClosed S) (hc : trueParam t r ∈ S) :
    ∃ m : EstimatorSequence Ω Chart, ∀ᵐ w ∂P, ∀ n ≥ 3,
      m.estimate n w ∈ domain ∩ S ∧
      IsMaxOn (extendedTotal (leftGaps s t r) logE n w) (domain ∩ S)
        (m.estimate n w) := by
  have hne : (domain ∩ S).Nonempty := ⟨trueParam t r,true_mem ht hr,hc⟩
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
    ((hmax n x).2 (FKMLProfile.attainment hS hne hn x hx))⟩

theorem consistent (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hc : trueParam t r ∈ S)
    (h : Held s t r S Q) : Consistent P Q (trueParam t r) := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have he := global_consistency ht hr (leftGaps s t r) Metric.isOpen_ball
    (Metric.mem_ball_self (x := trueParam t r) hε)
  have hd : ∀ᶠ i in highProbability P, dist (Q i.1 i.2) (trueParam t r) < ε := by
    filter_upwards [h,he] with i hi hall
    exact hall _ hi.1.1 ((hi.2 (show trueParam t r ∈ domain ∩ S from
      ⟨true_mem ht hr,hc⟩)).trans (le_add_of_nonneg_right zero_le_one))
  simpa only [not_lt] using highProbability_iff.mp hd

theorem chart_limit (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hc : trueParam t r ∈ S) (h : Held s t r S Q) :
    Tendsto (fun i ↦ toChart t r (Q i.1 i.2)) (highProbability P) (𝓝 (truth t r)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [← toChart_true ht0 hr0]
  exact (continuousAt_toChart ht0 hr0).tendsto.comp
    (highProbability_tendsto (consistent s ht hr hc h))

theorem local_max (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hc : trueParam t r ∈ S) (h : Held s t r S Q) :
    ∃ B, RegularChart t r B ∧ B ⊆ localSet t r ∧ ∀ᶠ i in highProbability P,
      toChart t r (Q i.1 i.2) ∈ B ∩ (fromChart t r ⁻¹' S) ∧
      IsMaxOn (likelihood s t r i.1 i.2) (B ∩ (fromChart t r ⁻¹' S)) (toChart t r (Q i.1 i.2)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  obtain ⟨R,hR,hreg⟩ := regular_neighborhood ht hr
  obtain ⟨a,ha,hsub⟩ := Metric.mem_nhds_iff.mp
    (inter_mem (localSet_mem ht hr) (Metric.ball_mem_nhds _ hR))
  refine ⟨_,hreg _ Metric.isOpen_ball (Metric.mem_ball_self ha)
    (hsub.trans inter_subset_right),hsub.trans inter_subset_left,?_⟩
  filter_upwards [h,(chart_limit s ht hr hc h).eventually (Metric.ball_mem_nhds _ ha)]
    with i hi hq
  have hm := (hsub hq).1
  have hiq := fromChart_toChart (q := Q i.1 i.2) ht0 hr0
    (show 0 < (Q i.1 i.2).2.1 from hm.1.1) (show 0 < (Q i.1 i.2).2.2 from hm.2.1.1)
  refine ⟨⟨hq,mem_preimage.mpr (hiq.symm ▸ hi.1.2)⟩,isMaxOn_iff.mpr fun z hz ↦ ?_⟩
  have hn := (hsub hz.1).1
  rw [← likelihood_fromChart s hn,← likelihood_fromChart s hm,hiq]
  exact hi.2 (show fromChart t r z ∈ domain ∩ S from ⟨fromChart_mem hn,hz.2⟩)

theorem competitive (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hc : trueParam t r ∈ S) (h : Held s t r S Q) :
    ∀ᶠ i in highProbability P, likelihood s t r i.1 i.2 (truth t r) ≤
      likelihood s t r i.1 i.2 (toChart t r (Q i.1 i.2)) := by
  obtain ⟨B,hB,_,hmax⟩ := local_max s ht hr hc h
  filter_upwards [hmax] with i hi
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have he : fromChart t r (truth t r) = trueParam t r := by
    rw [← toChart_true ht0 hr0]
    exact fromChart_toChart ht0 hr0 ht0 hr0
  exact hi.2 (show truth t r ∈ B ∩ (fromChart t r ⁻¹' S) from
    ⟨hB.mem,mem_preimage.mpr (he.symm ▸ hc)⟩)

end Asymptotics.FKMLHeld
