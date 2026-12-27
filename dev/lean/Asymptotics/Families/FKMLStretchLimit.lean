module

public import Asymptotics.Families.FKMLStretchSum
public import Asymptotics.Families.FKMLStretchCompare
public import Asymptotics.Families.FKMLStretchPeak
import all Asymptotics.Families.FKMLStretchClose
public import Asymptotics.Families.FKMLShiftLimit
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global joint law for scale and slow shape at a fractional FKML endpoint

## Deviations
Issue #114. Location and the fractional shape stay at truth. The joint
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
variable {a b : Option ℝ} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

/-- Relative scale has the endpoint rate, independently of the limiting
slow-shape error at rate √n. At −1 the slow error is projected onto [0,∞). -/
theorem scale_slow_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : HeldFit s hq q.1.1 none a b Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) ^ (orient d q).2.1 * ((Q n w).1.2 / q.1.2 - 1), slowError d q Q n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1))
        (slowProjection (orient d q).2.1 (orient d q).2.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal)) := by
  obtain ⟨B, hmB, hfB⟩ := scale_reference s hq
  have h := stretch_bound (fromSide s d) (orient_domain d hq) ht hr
  have hcompare := stretch_compare s d hq ht hr hd hr' hf hfB h
  have hclose := stretch_close_of_compare s d hq ht hr hd hf hfB hcompare
  have hj := slow_limit_of_peak_close s d ht hr hm (stretch_peak s d hq ht hr hmB hfB) hclose
  have ha (n : ℕ) : AEMeasurable (fun w ↦
      ((n : ℝ) ^ (orient d q).2.1 * ((Q n w).1.2 / q.1.2 - 1), slowError d q Q n w)) P := by
    exact AEMeasurable.prodMk (by fun_prop) (hj.forall_aemeasurable n).snd
  refine limit_of_sub_tendstoInMeasure hj ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hj.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [hf] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [hw] with n hn
  have hs := stretch_shift d hq (by linarith [ht.1]) hd hn.1.2
  simp only [scaledShift, hs, sub_self]

/-- A measurable selector attaining the global maximum from n = 3 almost
surely is strongly consistent and realizes the joint limiting law. -/
theorem exists_scale_slow_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none) :
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ holds (some q.1.1) none a b ∧
        IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ holds (some q.1.1) none a b)
          (M.estimate n w)) ∧ Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦
      ((n : ℝ) ^ (orient d q).2.1 * ((M.estimate n w).1.2 / q.1.2 - 1),
        slowError d q M.estimate n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1))
        (slowProjection (orient d q).2.1 (orient d q).2.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal)) := by
  have hk : q ∈ holds (some q.1.1) none a b := by
    cases d <;> simp [side, orient] at hd hr' <;> simp [hd, hr', holds, allowed]
  obtain ⟨M, hM⟩ := Strong.selection hq (observed s hq) (holds_closed _ _ _ _) hk
  refine ⟨M, hM, scale_slow_limit s d hq ht hr hd hr'
    (fun n ↦ (M.measurable_estimate n).aemeasurable) ?_⟩
  filter_upwards [hM] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

end Asymptotics.FKMLMixed
