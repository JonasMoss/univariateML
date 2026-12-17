module

public import Asymptotics.Families.SgedMeanSelectorEnvelope

set_option linter.style.header false

/-! # A measurable winner for the mean-held SGED experiment

The selection chart uses negative coordinates for hard sides and positive
coordinates for soft sides. The hard constraints become continuous clamps
on the common displacement within each of the four open strata. This
gives a fixed sigma-compact search space even when the two first arrivals
are different.

## Deviations

Feasibility holds on every path. Optimality requires a good path and
attainment of the global maximum.
-/

@[expose] public section
open Set Real Filter Topology
namespace Asymptotics.SgedMean
open BhattRace BhattExperiment

namespace Selector

def chart : Set Pt := {x | x.2.1 ≠ 0 ∧ x.2.2 ≠ 0}

theorem chart_sigma : IsSigmaCompact chart := by
  have h : IsOpen chart := (isOpen_ne_fun (by fun_prop) continuous_const).inter
    (isOpen_ne_fun (by fun_prop) continuous_const)
  let := h.isLocallyClosed.locallyCompactSpace
  exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance

theorem chart_nonempty : chart.Nonempty :=
  ⟨(0,1,1), one_ne_zero, one_ne_zero⟩

noncomputable def clamp (z a p : ℝ) := if 0 < p then z else max z (-a)

noncomputable def decode (d : Data) (x : Pt) : Pt :=
  (clamp (clamp x.1 (d.1 true) x.2.1) (d.1 false) x.2.2, max 0 x.2.1, max 0 x.2.2)

theorem decode_mem (w : Path) (x : Pt) : decode (encode w) x ∈ space w := by
  refine ⟨le_max_left _ _, le_max_left _ _, ?_, ?_⟩
  · change max 0 x.2.1 = 0 → 0 ≤ base false w true +
      clamp (clamp x.1 (base false w true) x.2.1) (base false w false) x.2.2
    intro h
    have hp : ¬ 0 < x.2.1 := not_lt.mpr ((le_max_right _ _).trans_eq h)
    simp only [clamp, ite_eq_right hp, ← neg_le_iff_add_nonneg']
    split
    · exact le_max_right _ _
    · exact (le_max_right _ _).trans (le_max_left _ _)
  · change max 0 x.2.2 = 0 → 0 ≤ base false w false +
      clamp (clamp x.1 (base false w true) x.2.1) (base false w false) x.2.2
    intro h
    have hp : ¬ 0 < x.2.2 := not_lt.mpr ((le_max_right _ _).trans_eq h)
    rw [clamp, ite_eq_right hp, ← neg_le_iff_add_nonneg']
    exact le_max_right _ _

private theorem lift_side {z a p : ℝ} (hp : 0 ≤ p) (ha : p = 0 → 0 ≤ a + z) :
    ∃ q : ℝ, q ≠ 0 ∧ max 0 q = p ∧ clamp z a q = z := by
  rcases hp.eq_or_lt with h | h
  · subst p
    refine ⟨-1, by norm_num, by norm_num, ?_⟩
    rw [clamp, ite_eq_right (by norm_num), max_eq_left (neg_le_iff_add_nonneg'.mpr (ha rfl))]
  · exact ⟨p,h.ne',max_eq_right hp,ite_eq_left h⟩

theorem onto {w : Path} {x : Pt} (hx : x ∈ space w) :
    ∃ y ∈ chart, decode (encode w) y = x := by
  obtain ⟨p,hp,hp',ha⟩ := lift_side hx.1 hx.2.2.1
  obtain ⟨q,hq,hq',hb⟩ := lift_side hx.2.1 hx.2.2.2
  refine ⟨(x.1,p,q),⟨hp,hq⟩,?_⟩
  simp only [decode, encode, ha, hb, hp', hq']

theorem clamp_cont {X : Type*} [TopologicalSpace X] {x : X} {z a p : X → ℝ}
    (hz : ContinuousAt z x) (ha : ContinuousAt a x) (hp : ContinuousAt p x)
    (hn : p x ≠ 0) : ContinuousAt (fun y ↦ clamp (z y) (a y) (p y)) x := by
  rcases lt_or_gt_of_ne hn with h | h
  · have hc : ContinuousAt (fun y ↦ max (z y) (-(a y))) x := by fun_prop
    exact hc.congr_of_eventuallyEq ((hp.eventually (gt_mem_nhds h)).mono
      fun _ hy ↦ ite_eq_right (not_lt.mpr hy.le))
  · exact hz.congr_of_eventuallyEq ((hp.eventually (lt_mem_nhds h)).mono
      fun _ hy ↦ ite_eq_left hy)

theorem decode_cont : ContinuousOn (Function.uncurry decode) (univ ×ˢ chart) := by
  intro x hx
  apply ContinuousAt.continuousWithinAt
  unfold Function.uncurry decode
  refine ContinuousAt.prodMk (clamp_cont (clamp_cont ?_ ?_ ?_ hx.2.1) ?_ ?_ hx.2.2) ?_
  all_goals fun_prop

theorem clamp_measurable {X : Type*} [MeasurableSpace X] {z a p : X → ℝ}
    (hz : Measurable z) (ha : Measurable a) (hp : Measurable p) :
    Measurable (fun x ↦ clamp (z x) (a x) (p x)) :=
  Measurable.ite (measurableSet_lt measurable_const hp) hz (hz.max ha.neg)

theorem decode_measurable : Measurable (Function.uncurry decode) := by
  unfold Function.uncurry decode
  refine Measurable.prodMk (clamp_measurable (clamp_measurable ?_ ?_ ?_) ?_ ?_) ?_
  all_goals fun_prop

noncomputable def target (d : Data) (x : Pt) := envelope (d,decode d x)

theorem target_usc :
    UpperSemicontinuousOn (Function.uncurry target) (univ ×ˢ chart) :=
  (envelope_usc.upperSemicontinuousOn (s := univ)).comp
    (continuous_fst.continuousOn.prodMk decode_cont) (mapsTo_univ _ _)

theorem target_eq {w : Path} (hw : Good w) (x : Pt) :
    target (encode w) x = criterion w (decode (encode w) x) :=
  envelope_eq hw (decode_mem _ _)

end Selector

open Selector

theorem choose :
    ∃ g : Path → Pt, Measurable g ∧ ∀ w, g w ∈ space w ∧
      (Good w → (∃ x ∈ space w, IsMaxOn (criterion w) (space w) x) →
        IsMaxOn (criterion w) (space w) (g w)) := by
  obtain ⟨f, hf, hm⟩ := exists_measurable_argmax_when_attained (F := target)
    chart_sigma chart_nonempty (fun _ h _ _ ↦ target_usc.mono (prod_mono_right h))
  refine ⟨fun w ↦ decode (encode w) (f (encode w)),
    decode_measurable.comp (encode_measurable.prodMk (hf.comp encode_measurable)),
    fun w ↦ ⟨decode_mem _ _, ?_⟩⟩
  rintro hw ⟨x,hx,hmax⟩
  obtain ⟨y,hy,he⟩ := onto hx
  have ht : IsMaxOn (target (encode w)) chart y := by
    apply isMaxOn_iff.mpr
    intro z _
    rw [target_eq hw, target_eq hw, he]
    exact EReal.coe_le_coe (hmax (decode_mem _ _))
  apply isMaxOn_iff.mpr
  intro z hz
  obtain ⟨u,hu,rfl⟩ := onto hz
  have hle : target (encode w) u ≤ target (encode w) (f (encode w)) :=
    (hm _).2 ⟨y,hy,ht⟩ hu
  rwa [target_eq hw, target_eq hw, EReal.coe_le_coe_iff] at hle

noncomputable def winner := choose.choose

theorem measurable_winner : Measurable winner := choose.choose_spec.1

theorem winner_mem (w : Path) : winner w ∈ space w := (choose.choose_spec.2 w).1

theorem spec {w : Path} (hw : Good w)
    (hex : ∃ x ∈ space w, IsMaxOn (criterion w) (space w) x) :
    winner w ∈ space w ∧ IsMaxOn (criterion w) (space w) (winner w) :=
  ⟨winner_mem w, (choose.choose_spec.2 w).2 hw hex⟩

theorem measurable_fraction : Measurable (Function.uncurry fraction) := by
  unfold Function.uncurry fraction
  exact Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
    (Measurable.ite (measurableSet_lt
      ((BhattSelector.base_measurable false true).comp measurable_fst)
      ((BhattSelector.base_measurable false false).comp measurable_fst))
      measurable_const measurable_const) (by fun_prop)

theorem measurable_criterion : Measurable (Function.uncurry criterion) := by
  have side (b : Bool) {p : Path × Pt → ℝ} (hp : Measurable p) :
      Measurable fun d : Path × Pt ↦ SgedFree.penalty d.1 b
        (d.2.1 + eulerMascheroniConstant * p d) (p d) := by
    unfold SgedFree.penalty GedMoving.limit
    refine Measurable.ite (measurableSet_eq_fun hp measurable_const) measurable_const
      (Measurable.tsum fun i ↦ ?_)
    have hm : MeasurableSet {d : Path × Pt | d.1.1 i = b} :=
      measurableSet_eq_fun ((measurable_pi_apply i).comp measurable_fst.fst) measurable_const
    unfold GedMoving.term BhattDepth.arrival
    exact Measurable.ite hm (by fun_prop) measurable_const
  unfold Function.uncurry criterion
  exact Measurable.sub (by fun_prop)
    ((side true measurable_snd.snd.fst).add (side false measurable_snd.snd.snd))

noncomputable def value (w : Path) := criterion w (winner w)

theorem measurable_value : Measurable value :=
  measurable_criterion.comp (measurable_id.prodMk measurable_winner)

theorem value_isLUB {w : Path} (hw : Good w)
    (hex : ∃ x ∈ space w, IsMaxOn (criterion w) (space w) x) :
    IsLUB (criterion w '' space w) (value w) := by
  refine IsGreatest.isLUB ⟨mem_image_of_mem _ (winner_mem w), ?_⟩
  rintro _ ⟨x,hx,rfl⟩
  exact (spec hw hex).2 hx

end Asymptotics.SgedMean
