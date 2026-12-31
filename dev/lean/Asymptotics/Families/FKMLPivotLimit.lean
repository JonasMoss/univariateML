module

public import Asymptotics.Families.FKMLPivotCompare
public import Asymptotics.Families.FKMLPivotNuisance
public import Asymptotics.Families.FKMLPivotPeak
public import Asymptotics.Families.FKMLPivotVariance
public import Asymptotics.Families.FKMLPivotSum
public import Asymptotics.Families.FKMLPivotWeakLimit
public import Asymptotics.Families.FKMLStrongSelection
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global FKML laws for a free fast shape with location or scale

## Deviations
Issue #114. The slow shape stays fixed, including at its lower constraint.
The fit varies the fast shape jointly with location when k is false,
or jointly with scale when k is true. The first result applies to any
measurable fit that almost surely eventually attains the global maximum.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

open ProbabilityTheory Asymptotics.Endpoint

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {q : Chart} {Q : ℕ → Ω → Chart}

/-- In either orientation the outward endpoint and the fast shape have
independent limits. The shape has the root-n rate when either nuisance
parameter is free to preserve the fractional endpoint. -/
theorem pivot_limit (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : PivotFit s hq d k Q) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, pivotError d q Q n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1)) id) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 ((pivotInfo k (orient d q).2.1 (orient d q).2.2)⁻¹).toNNReal)) := by
  obtain ⟨B,hfB,hpB,haB⟩ := pivot_reference s d k hq ht hr
  have hz := orient_domain d hq
  have h := pivot_bound k (fromSide s d) hz ht hr
  have hc := pivot_compare s d k hq ht hr hf hfB h
  exact pivot_limit_of_peak_close s d k ht hr hm hpB haB
    (pivot_close_of_compare s d k ht hr hc)

/-- A measurable choice of global maximizers for every sample size from
three onwards, with strong consistency and the endpoint and shape law. -/
theorem exists_pivot_limit (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ M : EstimatorSequence Ω Chart, (∀ᵐ w ∂P,
      (∀ n ≥ 3, M.estimate n w ∈ domain ∩ pivotHolds d k q ∧
        IsMaxOn (extendedTotal (observed s hq) logE n w)
          (domain ∩ pivotHolds d k q) (M.estimate n w)) ∧
      Tendsto (fun n ↦ M.estimate n w) atTop (𝓝 q)) ∧
    TendstoInDistribution (fun n w ↦
      (scaledShift d q M.estimate n w, pivotError d q M.estimate n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1)) id) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 ((pivotInfo k (orient d q).2.1 (orient d q).2.2)⁻¹).toNNReal)) := by
  have hk : q ∈ pivotHolds d k q := by
    cases d <;> cases k <;> simp [pivotHolds, holds, allowed]
  have hc : IsClosed (pivotHolds d k q) := holds_closed _ _ _ _
  obtain ⟨M,hM⟩ := Strong.selection hq (observed s hq) hc hk
  refine ⟨M, hM, pivot_limit s d k hq ht hr (fun n ↦
    (M.measurable_estimate n).aemeasurable) ?_⟩
  filter_upwards [hM] with w hw
  filter_upwards [eventually_ge_atTop 3] with n hn using hw.1 n hn

/-- At the root-n scale a change in the fast shape is exactly offset
by the nuisance parameter in the limit. Location uses the reflected
coordinate when the right endpoint is fast. -/
theorem pivot_joint_limit (s : IIDSample P unitLaw) (d k : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : PivotFit s hq d k Q) :
    TendstoInDistribution (fun n w ↦
      (scaledShift d q Q n w, pivotError d q Q n w, pivotNuisance d q k Q n w)) atTop
      (fun z : PoissonSpace × ℝ ↦ (poissonRoot (1 / (orient d q).2.1) z.1, z.2,
        if k then z.2 / (orient d q).2.1 else -z.2 / (orient d q).2.1 ^ 2))
      (fun _ ↦ P) ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 ((pivotInfo k (orient d q).2.1 (orient d q).2.2)⁻¹).toNNReal)) :=
  pivot_nuisance_of_limit s d k hq ht hr hm hf (pivot_limit s d k hq ht hr hm hf)

end Asymptotics.FKMLMixed
