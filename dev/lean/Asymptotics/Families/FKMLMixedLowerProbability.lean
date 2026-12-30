module

public import Asymptotics.Families.FKMLMixedLowerReference
public import Asymptotics.Families.FKMLMixedGainPath
import all Asymptotics.Families.FKMLPivotWeakLimit
import all Asymptotics.Families.FKMLPivotCompare
import all Asymptotics.Families.FKMLMixedHeldPole
public import Asymptotics.Families.FKMLMixedLocation
public import Asymptotics.Families.FKMLPivotPeak
public import Asymptotics.Families.FKMLCriticalLocation
import all Asymptotics.Edge.Poisson
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Removing the slow-shape reference windows

At the critical rate all bounded reference shifts preserve enough of
every gap. Above one half use the empirical pole equation and tightness
of the minimum and the pole score to obtain the same conclusion.

## Deviations
A fixed fast shape below one is required. The slow truth is minus one
and all holds are the original physical holds.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open RealInnerProductSpace
namespace Asymptotics.FKMLMixed.Lower

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {q z : Chart} {f : Free} {Q : ℕ → Ω → Chart}
  {n : ℕ} {w : Ω} {t r ε R : ℝ}

open FKMLCritical (projectClosed)
variable {d : Bool}

omit [IsProbabilityMeasure P] in
private theorem measurable (d : Bool) (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (fun w ↦ (orient d (Q n w)).2.2) P := by
  cases d
  · exact (hm n).snd.snd
  exact (hm n).snd.fst

theorem critical (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (he : (orient d q).2.2 = -1)
    (hc : (orient d q).2.1 = 1 / 2) (hf : f.slow = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (hfit : MultiFit s hq d f Q) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      Decision ht hr f ε (central s d q i.1 i.2) (orient d (Q i.1 i.2)).2.2 := by
  obtain ⟨B,hM,hB⟩ := location_reference s hq
  have hbase := FKMLCritical.location_joint s d hq hc hr hM hB
  have hj := hbase.continuous_comp (continuous_id.prodMk ((cont ht hr f).comp continuous_snd))
  apply highProbability_of_bounded (boundedInProbability_of_limit hj)
  intro R hR
  obtain ⟨η,hη,href⟩ := reference s d hq ht hr he hf hfit (B:=B) hB hR hε
  have hsep := FKMLCritical.separation (fromSide s d) (orient_domain d hq).2.2 hR one_pos
  refine highProbability_of_ae_imp hsep ?_ ?_
  · intro n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hj.forall_aemeasurable n).norm aemeasurable_const).compl.union
      (measurable_decision ht hr (hbase.forall_aemeasurable n).snd (measurable d hm n))
  filter_upwards [href] with w hw
  filter_upwards [hw,sizes ht hR hη] with n hn hs hclear hpair
  let b := shift (orient d q) (orient d (B n w))
  have hb : |criticalRate n * b| ≤ R := (norm_fst_le _).trans ((norm_fst_le _).trans hpair)
  obtain ⟨hb₁,hb₂⟩ := hs b (by rw [ite_eq_left hc];exact hb)
  have hcl := (hclear b hb).1
  rw [← hc] at hcl
  exact hn hb₁ hb₂ ((norm_snd_le _).trans ((norm_fst_le _).trans hpair))
    ((norm_snd_le _).trans hpair) hcl

attribute [local instance] poissonLaw_probability

theorem fractional (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (he : (orient d q).2.2 = -1)
    (hc : 1 / 2 < (orient d q).2.1) (hf : f.slow = true)
    (hm : ∀ n, AEMeasurable (Q n) P) (hfit : MultiFit s hq d f Q) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      Decision ht hr f ε (central s d q i.1 i.2) (orient d (Q i.1 i.2)).2.2 := by
  let z := orient d q
  let g := gaps s d q
  have ht' : z.2.1 ∈ Ioo (1 / 2 : ℝ) 1 := ⟨hc,ht.2⟩
  have hr' := (orient_domain d hq).2.2
  obtain ⟨B,hB,hp,ha⟩ := pivot_reference s d false hq ht' hr
  unfold PeakLaw at hp
  have hx := hp.continuous_comp (continuous_id.prodMk ((cont ht hr f).comp continuous_snd))
  apply highProbability_of_bounded (boundedInProbability_of_limit hx)
  intro R hR
  apply highProbability_of_bounded (truth_tight ht' hr' g)
  intro L hL
  apply highProbability_of_bounded (min_tight ht' hr' g)
  intro A hA
  have hα : 0 < 1/z.2.1 - 1 := sub_pos.mpr (exponent ht').1
  let M := 1 + (1+L) / (1/z.2.1 - 1) * A
  let D := R + M
  have hM : 0 < M := by unfold M; positivity
  have hD : 0 < D := by unfold D; positivity
  have hRD : R ≤ D := by unfold D; linarith
  obtain ⟨η,hη,href⟩ := reference s d hq ht hr he hf hfit hB hD hε
  refine highProbability_of_ae_imp ha ?_ ?_
  · intro n
    have hmin := (aemeasurable_sampleMin g n).const_mul ((n : ℝ)^z.2.1)
    have hobs (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or,ofPred_or]
    apply (nullMeasurableSet_le hmin.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hme aemeasurable_const).compl.union
    apply (nullMeasurableSet_le (hx.forall_aemeasurable n).norm aemeasurable_const).compl.union
    exact measurable_decision ht hr (hp.forall_aemeasurable n).snd (measurable d hm n)
  filter_upwards [sample_interior s,href] with w hw hw'
  filter_upwards [hw',sizes ht hD hη,eventually_gt_atTop 0]
    with n hn hs hn₀ ha' hmin hpole hpair
  let Y := peakData s d q B n w
  let b := shift z (orient d (B n w))
  have hY : ‖Y‖ ≤ D := ((norm_fst_le _).trans hpair).trans hRD
  have hb : |(n : ℝ)^z.2.1*b| ≤ D := (norm_fst_le Y.1).trans ((norm_fst_le Y).trans hY)
  have hb' := (hs b (by rw [ite_eq_right hc.ne'];exact hb)).2
  have hpos (i : ℕ) : 0 < g.obs i w := by
    rw [gaps_obs s d hw]
    have hu := mark_mem d (hw i)
    exact (rpow_pos_of_pos hu.1 z.2.1).trans_le
      (power_le_gap (by linarith [ht.1] : 0 < z.2.1) hr' ⟨hu.1.le,hu.2⟩)
  obtain ⟨hpositive,hrel⟩ := reference_clearance ht' g hn₀ hpos hL hmin hpole ha'
  have hclear := all_clear s d (q:=q) (b:=b) (show 0 < D+1 by positivity) hn₀ hw
    (hrel.trans (mul_le_mul_of_nonneg_right (show M ≤ D+1 by unfold D; linarith) hpositive.le))
  exact hn hb hb' ((norm_snd_le Y).trans hY) (((norm_snd_le _).trans hpair).trans hRD) hclear

end Asymptotics.FKMLMixed.Lower
