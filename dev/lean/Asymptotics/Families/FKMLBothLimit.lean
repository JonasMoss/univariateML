module

public import Asymptotics.Families.FKMLBothSum
public import Asymptotics.Families.FKMLBothCompare
public import Asymptotics.Families.FKMLBothPeak
public import Asymptotics.Families.FKMLBothClose
public import Asymptotics.Families.FKMLShiftLimit
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global joint law for both shapes at a fractional FKML endpoint

## Deviations
Issue #114. Location and scale stay at truth. The joint
fit is measurable and almost surely eventually globally maximizing.
The slow shape may be at its lower constraint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

open ProbabilityTheory Asymptotics.Endpoint

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart}
variable {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

/-- Both shape errors at their natural rates, in fast and slow order.
The first limit is minus t times the Poisson root. The independent
second limit is projected onto [0,∞) at the lower constraint. -/
theorem both_shapes_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : HeldFit s hq q.1.1 (some q.1.2) none none Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) ^ (orient d q).2.1 * ((orient d (Q n w)).2.1 - (orient d q).2.1),
        slowError d q Q n w)) atTop
      (Prod.map (fun z ↦ -poissonRoot (1 / (orient d q).2.1) z * (orient d q).2.1)
        (slowProjection (orient d q).2.1 (orient d q).2.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal)) := by
  obtain ⟨a,b,hd,hs,B,hfB,hpeak⟩ := both_reference s d hq ht hr
  have h := both_bound (fromSide s d) (orient_domain d hq) ht hr
  have hcomp := both_compare s d hq ht hr hd hs hf hfB h
  have hclose := both_close_of_compare s d hq ht hr hd hs hf hfB hcomp
  have hj := slow_limit_of_peak_close s d ht hr hm hpeak hclose
  have hk : q ∈ holds (some q.1.1) (some q.1.2) none none := by simp [holds, allowed]
  let T := fun n w ↦ (orient d (Q n w)).2.1
  have hT (n : ℕ) : AEMeasurable (T n) P := by
    cases d
    · exact (hm n).snd.fst
    exact (hm n).snd.snd
  have ht0 : 0 < (orient d q).2.1 := by linarith [ht.1]
  have hc : ∀ᵐ w ∂P, Tendsto (fun n ↦ T n w) atTop (𝓝 (orient d q).2.1) := by
    filter_upwards [Strong.held_mle hq (observed s hq), hf] with w hw hfit
    have hl := (hw _ _ _ _ hk).2 (fun n ↦ Q n w) hfit
    cases d
    · exact hl.snd_nhds.fst_nhds
    exact hl.snd_nhds.snd_nhds
  have ht' := tendstoInMeasure_of_tendsto_ae (fun n ↦ (hT n).aestronglyMeasurable) hc
  have hl := hj.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun x : (ℝ × ℝ) × ℝ ↦ (-x.1.1 * x.2, x.1.2)) by fun_prop) ht' hT
  have ha (n : ℕ) : AEMeasurable (fun w ↦
      ((n : ℝ) ^ (orient d q).2.1 * (T n w - (orient d q).2.1), slowError d q Q n w)) P :=
    (aemeasurable_const.mul ((hT n).sub aemeasurable_const)).prodMk (hj.forall_aemeasurable n).snd
  refine limit_of_sub_tendstoInMeasure hl ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hc, hf] with w hw hfit
  apply tendsto_const_nhds.congr'
  filter_upwards [hfit, hw.eventually_const_lt ht0] with n hn hn'
  have hz : (Q n w).1 = q.1 := Prod.ext hn.1.2.1.1 hn.1.2.1.2
  have he : (n : ℝ) ^ (orient d q).2.1 * (T n w - (orient d q).2.1) =
      -scaledShift d q Q n w * T n w := by
    unfold T
    rw [fast_shape_shift d hq ht0 hn' hz, scaledShift]
    ring
  symm
  apply sub_eq_zero.mpr
  exact Prod.ext he rfl

/-- A measurable global fit from sample size three with strong consistency
and the joint shape limit, for either orientation of the fast end. -/
theorem exists_both_shapes_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ holds (some q.1.1) (some q.1.2) none none ∧
        IsMaxOn (extendedTotal (observed s hq) logE n w)
          (domain ∩ holds (some q.1.1) (some q.1.2) none none) (M.estimate n w)) ∧
      Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) ^ (orient d q).2.1 * ((orient d (M.estimate n w)).2.1 - (orient d q).2.1),
        slowError d q M.estimate n w)) atTop
      (Prod.map (fun z ↦ -poissonRoot (1 / (orient d q).2.1) z * (orient d q).2.1)
        (slowProjection (orient d q).2.1 (orient d q).2.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal)) := by
  have hk : q ∈ holds (some q.1.1) (some q.1.2) none none := by simp [holds, allowed]
  obtain ⟨M, hM⟩ := Strong.selection hq (observed s hq) (holds_closed _ _ _ _) hk
  refine ⟨M, hM, both_shapes_limit s d hq ht hr
    (fun n ↦ (M.measurable_estimate n).aemeasurable) ?_⟩
  filter_upwards [hM] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

end Asymptotics.FKMLMixed
