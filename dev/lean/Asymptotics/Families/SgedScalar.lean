module

public import Asymptotics.Families.SgedFreeTransfer
public import Asymptotics.Families.SgedThinOrder
public import Asymptotics.Families.Twopiece4GedGlobalPoisson

set_option linter.style.header false

/-! # Scalar winners for the two SGED edges

Enumerate the marks of one sign, difference their times, and feed
the spacings to a measurable version of the scalar Poisson optimizer.
The two versions together yield a measurable free-skew limit report.

## Deviations

The conditional identification theorem uses only the marginal law of
each sign's marked arrivals. Independence is unnecessary here.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedScalar
open BhattRace (Path)
open BhattExperiment (Good base)
open BhattDepth (arrival)
open SgedThin (thinned)
open BhattSigns (idx)
open Twopiece4GedPathLaw (headTail)
open Twopiece4GedGlobalPoisson

noncomputable def times (x : ℕ → ℝ) (i : ℕ) := ∑ j ∈ Finset.range (i + 1), x j

noncomputable def diff (x : ℕ → ℝ) : ℕ → ℝ
  | 0 => x 0
  | i + 1 => x (i + 1) - x i

noncomputable def choose (x : ℕ → ℝ) :=
  (globalTuple_aemeasurable.mk globalTuple (headTail x)).1

noncomputable def winner (w : Path) (b : Bool) := choose (diff (thinned b w))

theorem times_measurable : Measurable times := by
  exact Measurable.of_eval fun i ↦ by unfold times; fun_prop

theorem diff_measurable : Measurable diff := by
  refine Measurable.of_eval ?_
  rintro (_|i)
  · exact measurable_pi_apply 0
  · exact (measurable_pi_apply _).sub (measurable_pi_apply _)

theorem choose_measurable : Measurable choose :=
  globalTuple_aemeasurable.measurable_mk.fst.comp Twopiece4GedPathLaw.headTail_measurable

theorem winner_measurable (b : Bool) : Measurable fun w ↦ winner w b :=
  choose_measurable.comp (diff_measurable.comp (SgedThin.measurable_thinned b))

theorem mass_measurable (b : Bool) :
    Measurable fun w ↦ GedMoving.limit w b 0 (winner w b) := by
  unfold GedMoving.limit
  refine Measurable.tsum fun i ↦ ?_
  have hm : MeasurableSet {w : Path | w.1 i = b} :=
    measurableSet_eq_fun ((measurable_pi_apply i).comp measurable_fst) measurable_const
  exact Measurable.ite hm (((show Measurable fun w : Path ↦ arrival w.2 i + 0 by
    unfold arrival; fun_prop).neg.div (winner_measurable b)).exp) measurable_const

theorem profile_measurable (b : Bool) :
    Measurable fun w ↦ SgedFree.profile w b (winner w b) := by
  have hp := winner_measurable b
  exact Measurable.ite (measurableSet_eq_fun hp measurable_const)
    (BhattSelector.base_measurable false b)
    (hp.mul ((measurable_const.add hp.log).sub (mass_measurable b).log))

theorem displacement_measurable (b : Bool) :
    Measurable fun w ↦ SgedFree.displacement w b (winner w b) := by
  have hp := winner_measurable b
  exact Measurable.ite (measurableSet_eq_fun hp measurable_const)
    (BhattSelector.base_measurable false b).neg (hp.mul ((mass_measurable b).div hp).log)

theorem target_measurable : Measurable fun w ↦ SgedFree.target w (winner w) := by
  have hl := displacement_measurable true
  have hr := displacement_measurable false
  have hp := winner_measurable true
  have hq := winner_measurable false
  have hflag (b : Bool) : Measurable fun w ↦ if winner w b = 0 then (1 : ℝ) else 0 :=
    Measurable.ite (measurableSet_eq_fun (winner_measurable b) measurable_const)
      measurable_const measurable_const
  refine ((hl.prodMk hr).prodMk (hp.prodMk hq)).prodMk
    (((hflag true).prodMk (hflag false)).prodMk
      (((profile_measurable true).add (profile_measurable false)).prodMk ?_))
  unfold SgedFreeMoments.result
  exact (((hr.sub hl).sub ((hq.sub hp).const_mul _)).div_const _).prodMk
    (((hl.add hr).sub ((hp.add hq).const_mul _)).div_const _)

theorem diff_times (x : ℕ → ℝ) : diff (times x) = x := by
  funext i
  cases i with
  | zero => simp [diff,times]
  | succ i => simp [diff,times,Finset.sum_range_succ x (i+1)]

theorem times_diff (x : ℕ → ℝ) : times (diff x) = x := by
  funext i
  induction i with
  | zero => simp [diff,times]
  | succ i ih =>
    unfold times at *
    rw [Finset.sum_range_succ _ (i+1), ih, diff]
    ring

theorem diff_preserving (b : Bool)
    (h : MeasurePreserving (thinned b) BhattRace.law (stdExpSpace.map times)) :
    MeasurePreserving (diff ∘ thinned b) BhattRace.law stdExpSpace := by
  refine MeasurePreserving.comp (f := thinned b) ⟨diff_measurable, ?_⟩ h
  rw [Measure.map_map diff_measurable times_measurable,
    show diff ∘ times = id from funext diff_times,Measure.map_id]

theorem choose_spec : ∀ᵐ x ∂stdExpSpace, 0 ≤ choose x ∧
    IsMaxOn (globalProfile (headTail x)) (Ici 0) (choose x) ∧
    ∀ t ≥ 0, IsMaxOn (globalProfile (headTail x)) (Ici 0) t → t = choose x := by
  have h : MeasurePreserving headTail stdExpSpace Twopiece4GedPathLaw.law :=
    ⟨Twopiece4GedPathLaw.headTail_measurable,Twopiece4GedPathLaw.headTail_law⟩
  filter_upwards [h.quasiMeasurePreserving.ae global_unique_ae,
    h.quasiMeasurePreserving.ae globalTuple_aemeasurable.ae_eq_mk] with x hx he
  obtain ⟨t,ht,hm,hu⟩ := hx
  have ht' : choose x = t := by
    unfold choose
    rw [← he]
    change globalShape (headTail x) = t
    have hg : ∃ t ≥ 0, IsMaxOn (globalProfile (headTail x)) (Ici 0) t := ⟨t,ht,hm⟩
    rw [globalShape, dite_eq_left hg]
    exact hu _ hg.choose_spec.1 hg.choose_spec.2
  rw [ht']
  exact ⟨ht,hm,hu⟩

variable {w : Path}

private theorem sum_side (hw : Good w) (b : Bool) {p : ℝ} (hp : 0 < p) :
    Summable (fun i ↦ exp (-thinned b w i / p)) ∧
    GedMoving.limit w b 0 p = ∑' i, exp (-thinned b w i / p) := by
  have hi := (BhattSigns.idx_strictMono hw.1 b).injective
  have he : GedMoving.term w b 0 p ∘ idx w.1 b = fun i ↦ exp (-thinned b w i / p) := by
    funext i
    simp only [Function.comp_apply,GedMoving.term,BhattSigns.idx_sign hw.1 b,ite_true,
      add_zero,thinned]
  rw [← he]
  refine ⟨(GedMoving.summable hw b _ hp).comp_injective hi, (hi.tsum_eq ?_).symm⟩
  intro i h
  have hs : w.1 i = b := by
    by_contra h'
    exact h (by simp [GedMoving.term,h'])
  exact ⟨_,Nat.nth_count (p := fun j ↦ w.1 j = b) hs⟩

open Twopiece4UniformSoftmin (offset edgeProfile_eq)

/-- The scalar Poisson profile agrees on the whole half-line, including
the value at the first arrival when the edge is hard. -/
theorem profile_eq (hw : Good w) (b : Bool) {x : ℕ → ℝ} (hx : ∀ j, 0 < x j)
    (he : times x = thinned b w) {p : ℝ} (hp : 0 ≤ p) :
    SgedFree.profile w b p = globalProfile (headTail x) p := by
  let u (i : ℕ) := x 0 + x 1 + offset (headTail x).1 i
  have h0 : thinned b w 0 = x 0 := by rw [← he]; simp [times]
  have ht : ∀ i, thinned b w (i+1) = u i := by
    intro i
    rw [← he, times, Finset.sum_range_succ']
    change Twopiece4GedRaceConvergence.gap x i + x 0 = _
    rw [Twopiece4GedPathLaw.gap_eq x hx]
    unfold u
    ring
  change base false w b = x 0 at h0
  by_cases hz : p = 0
  · simp [hz, SgedFree.profile, h0, globalProfile, Twopiece4UniformSoftmin.edgeProfile_zero,
      headTail]
  obtain ⟨hs,hm⟩ := sum_side hw b (hp.lt_of_ne (Ne.symm hz))
  have htail := hs.comp_injective (show Function.Injective (fun i : ℕ ↦ i + 1) from
    add_left_injective 1)
  simp only [Function.comp_def,ht] at htail
  rw [hs.tsum_eq_zero_add, show thinned b w 0 = x 0 from h0] at hm
  simp only [ht] at hm
  change SgedFree.profile w b p = Twopiece4UniformSoftmin.edgeProfile u (x 0) p
  rw [edgeProfile_eq _ _ _ hp (fun _ ↦ htail), SgedFree.profile, ite_eq_right hz,hm,
    Twopiece3PoissonProfileUnique.profile, ite_eq_right hz, Twopiece3PoissonProfileUnique.tailSum]
  ring

theorem identified_of_marginal
    (h : ∀ b, MeasurePreserving (thinned b) BhattRace.law (stdExpSpace.map times)) :
    ∀ᵐ w ∂BhattRace.law, SgedFree.Identified w (winner w) := by
  unfold SgedFree.Identified
  apply ae_all_iff.mpr
  intro b
  have hm := (diff_preserving b (h b)).quasiMeasurePreserving
  filter_upwards [BhattExperiment.good_ae,hm.ae Twopiece4GedPathLaw.raw_positive,hm.ae choose_spec]
    with w hw hx hc
  let x := diff (thinned b w)
  have he (p : ℝ) (hp : 0 ≤ p) : SgedFree.profile w b p = globalProfile (headTail x) p :=
    profile_eq hw b hx (times_diff _) hp
  have iff_max (p : ℝ) (hp : 0 ≤ p) : IsMaxOn (SgedFree.profile w b) (Ici 0) p ↔
      IsMaxOn (globalProfile (headTail x)) (Ici 0) p := by
    constructor
    · intro hm' q hq
      change globalProfile (headTail x) q ≤ globalProfile (headTail x) p
      rw [← he q hq,← he p hp]
      exact hm' hq
    · intro hm' q hq
      change SgedFree.profile w b q ≤ SgedFree.profile w b p
      rw [he q hq,he p hp]
      exact hm' hq
  exact ⟨hc.1,(iff_max _ hc.1).mpr hc.2.1,fun q hq hmq ↦ hc.2.2 q hq ((iff_max q hq).mp hmq)⟩

end Asymptotics.SgedScalar
